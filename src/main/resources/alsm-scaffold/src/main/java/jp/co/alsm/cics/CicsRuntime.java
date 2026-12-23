package jp.co.alsm.cics;

import java.io.BufferedReader;
import java.io.File;
import java.io.FileReader;
import java.math.BigDecimal;
import java.time.Instant;
import java.time.LocalDateTime;
import java.time.ZoneOffset;
import java.time.format.DateTimeFormatter;
import java.util.ArrayList;
import java.util.Collections;
import java.util.HashMap;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Locale;
import java.util.Map;
import java.util.NavigableMap;
import java.util.TreeMap;
import java.util.concurrent.ConcurrentHashMap;
import java.util.function.Function;

import org.slf4j.Logger;
import org.slf4j.LoggerFactory;

/**
 * Runtime execution context for CICS-converted COBOL programs.
 * Provides File Control (VSAM KSDS/ESDS emulation with UOW buffering), Program Control
 * (RETURN/XCTL/LINK/ABEND), BMS Terminal Exchange, TS/TD Queues, SYNCPOINT/ROLLBACK,
 * ASKTIME/FORMATTIME, and ASSIGN.
 */
public final class CicsRuntime {

	private static final Logger LOG = LoggerFactory.getLogger(CicsRuntime.class);
	private static final long EPOCH_1900_TO_1970_MS = 2208988800000L;
	private static final ThreadLocal<CicsRuntime> CURRENT = new ThreadLocal<CicsRuntime>() {
		@Override
		protected CicsRuntime initialValue() {
			return new CicsRuntime();
		}
	};

	private static final Map<String, Function<String, String>> LINK_REGISTRY =
			new ConcurrentHashMap<String, Function<String, String>>();

	public static CicsRuntime current() {
		return CURRENT.get();
	}

	public static void resetCurrent() {
		CURRENT.set(new CicsRuntime());
	}

	public static void clearCurrent() {
		CURRENT.remove();
	}

	public static void registerProgram(String programName, Function<String, String> handler) {
		if (programName != null && handler != null) {
			LINK_REGISTRY.put(programName.trim().toUpperCase(Locale.ROOT), handler);
		}
	}

	public static final class ScreenOutput {
		public final String map;
		public final String mapset;
		public final Object data;
		public final boolean erase;
		public final boolean dataOnly;
		public final boolean mapOnly;
		public final boolean freeKb;
		public final boolean alarm;
		public final boolean frset;
		public final Integer cursor;

		public ScreenOutput(String map, String mapset, Object data, boolean erase, boolean dataOnly,
				boolean mapOnly, boolean freeKb, boolean alarm, boolean frset, Integer cursor) {
			this.map = map;
			this.mapset = mapset;
			this.data = data;
			this.erase = erase;
			this.dataOnly = dataOnly;
			this.mapOnly = mapOnly;
			this.freeKb = freeKb;
			this.alarm = alarm;
			this.frset = frset;
			this.cursor = cursor;
		}
	}

	private static final class BrowseCursor {
		final String file;
		String currentKey;
		boolean beforeFirst = true;

		BrowseCursor(String file, String startKey) {
			this.file = file;
			this.currentKey = startKey;
		}
	}

	// EIB state
	private int eibresp = CicsResponse.NORMAL;
	private int eibresp2 = 0;
	private int eibcalen = 0;
	private String eibtrnid = "    ";
	private String eibaid = " ";
	private String eibds = "        ";
	private String eibreqid = "        ";
	private String incomingCommarea = "";
	private String currentProgram = "ALSMCICS";
	private String invokingProgram = "";
	private String userId = "ALSMUSER";
	private String applId = "ALSMCICS";
	private String sysId = "ALSM";

	// Program control outputs
	private String nextProgram;
	private String nextTransid;
	private String nextCommarea;

	// Datasets & UOW transaction buffer
	private final Map<String, NavigableMap<String, String>> datasets =
			new ConcurrentHashMap<String, NavigableMap<String, String>>();
	private final Map<String, Map<String, String>> uowWrites = new LinkedHashMap<String, Map<String, String>>();
	private final Map<String, List<String>> uowDeletes = new LinkedHashMap<String, List<String>>();
	private final Map<String, String> lockedUpdateKey = new HashMap<String, String>();
	private final Map<String, BrowseCursor> cursors = new HashMap<String, BrowseCursor>();

	// Queues & Terminal
	private final Map<String, List<String>> tsQueues = new ConcurrentHashMap<String, List<String>>();
	private final Map<String, List<String>> tdQueues = new ConcurrentHashMap<String, List<String>>();
	private final Map<String, Object> incomingScreenInputs = new HashMap<String, Object>();
	private final List<ScreenOutput> screenOutputs = new ArrayList<ScreenOutput>();
	private final Map<String, Runnable> conditionHandlers = new HashMap<String, Runnable>();
	private final Map<String, Runnable> aidHandlers = new HashMap<String, Runnable>();
	private Runnable abendHandler;

	public int getEibresp() { return eibresp; }
	public int getEibresp2() { return eibresp2; }
	public int getEibcalen() { return eibcalen; }
	public String getEibtrnid() { return eibtrnid; }
	public String getEibaid() { return eibaid; }
	public String getEibds() { return eibds; }
	public String getEibreqid() { return eibreqid; }
	public String getIncomingCommarea() { return incomingCommarea; }
	public String getNextProgram() { return nextProgram; }
	public String getNextTransid() { return nextTransid; }
	public String getNextCommarea() { return nextCommarea; }
	public List<ScreenOutput> getScreenOutputs() { return Collections.unmodifiableList(screenOutputs); }

	public void setSessionContext(String transid, String program, String commarea, String aid) {
		if (transid != null) this.eibtrnid = transid;
		if (program != null) this.currentProgram = program;
		this.incomingCommarea = commarea == null ? "" : commarea;
		this.eibcalen = this.incomingCommarea.length();
		if (aid != null) this.eibaid = aid;
	}

	public void setScreenInput(String map, Object data) {
		if (map != null) {
			incomingScreenInputs.put(map.trim().toUpperCase(Locale.ROOT), data);
		}
	}

	public void registerDataset(String file, Map<String, String> initialRecords) {
		String key = normName(file);
		NavigableMap<String, String> map = new TreeMap<String, String>();
		if (initialRecords != null) {
			map.putAll(initialRecords);
		}
		datasets.put(key, map);
	}

	private NavigableMap<String, String> resolveDataset(String file) {
		String name = normName(file);
		this.eibds = name;
		NavigableMap<String, String> ds = datasets.get(name);
		if (ds != null) {
			return ds;
		}
		String path = System.getProperty(name, System.getenv(name));
		if (path != null && !path.trim().isEmpty()) {
			File f = new File(path.trim());
			if (f.exists() && f.isFile()) {
				NavigableMap<String, String> loaded = new TreeMap<String, String>();
				try (BufferedReader br = new BufferedReader(new FileReader(f))) {
					String line;
					int idx = 0;
					while ((line = br.readLine()) != null) {
						String k = line.length() >= 11 ? line.substring(0, 11) : String.format("%011d", idx++);
						loaded.put(k, line);
					}
					datasets.put(name, loaded);
					return loaded;
				} catch (Exception e) {
					LOG.warn("Failed loading CICS dataset {} from {}", name, path, e);
				}
			}
		}
		return null;
	}

	private String readEffectiveRecord(String file, String key) {
		String dsName = normName(file);
		List<String> deleted = uowDeletes.get(dsName);
		if (deleted != null && deleted.contains(key)) {
			return null;
		}
		Map<String, String> staged = uowWrites.get(dsName);
		if (staged != null && staged.containsKey(key)) {
			return staged.get(key);
		}
		NavigableMap<String, String> ds = resolveDataset(dsName);
		return ds == null ? null : ds.get(key);
	}

	private NavigableMap<String, String> effectiveDatasetView(String file) {
		String dsName = normName(file);
		NavigableMap<String, String> ds = resolveDataset(dsName);
		if (ds == null) {
			return null;
		}
		NavigableMap<String, String> view = new TreeMap<String, String>(ds);
		Map<String, String> staged = uowWrites.get(dsName);
		if (staged != null) {
			view.putAll(staged);
		}
		List<String> deleted = uowDeletes.get(dsName);
		if (deleted != null) {
			for (String k : deleted) {
				view.remove(k);
			}
		}
		return view;
	}

	private void setResp(int resp, int resp2) {
		this.eibresp = resp;
		this.eibresp2 = resp2;
	}

	private static String normName(String name) {
		return name == null ? "" : name.trim().replaceAll("^['\"]|['\"]$", "").toUpperCase(Locale.ROOT);
	}

	// --- File Control ---

	public String read(String file, String ridfld, boolean update, boolean equal, boolean gteq) {
		String dsName = normName(file);
		NavigableMap<String, String> view = effectiveDatasetView(dsName);
		if (view == null) {
			setResp(CicsResponse.FILENOTFOUND, 1);
			return null;
		}
		String key = ridfld == null ? "" : ridfld;
		String matchedKey = null;
		if (gteq && !equal) {
			matchedKey = view.ceilingKey(key);
		} else if (view.containsKey(key)) {
			matchedKey = key;
		}
		if (matchedKey == null) {
			setResp(CicsResponse.NOTFND, 0);
			return null;
		}
		if (update) {
			lockedUpdateKey.put(dsName, matchedKey);
		}
		setResp(CicsResponse.NORMAL, 0);
		return view.get(matchedKey);
	}

	public void write(String file, String ridfld, String record) {
		String dsName = normName(file);
		NavigableMap<String, String> view = effectiveDatasetView(dsName);
		if (view == null) {
			datasets.putIfAbsent(dsName, new TreeMap<String, String>());
			view = effectiveDatasetView(dsName);
		}
		String key = ridfld == null ? "" : ridfld;
		if (view.containsKey(key)) {
			setResp(CicsResponse.DUPREC, 0);
			return;
		}
		uowWrites.computeIfAbsent(dsName, k -> new LinkedHashMap<String, String>()).put(key, record == null ? "" : record);
		List<String> dels = uowDeletes.get(dsName);
		if (dels != null) dels.remove(key);
		setResp(CicsResponse.NORMAL, 0);
	}

	public void rewrite(String file, String ridfld, String record) {
		String dsName = normName(file);
		NavigableMap<String, String> view = effectiveDatasetView(dsName);
		if (view == null) {
			setResp(CicsResponse.FILENOTFOUND, 1);
			return;
		}
		String key = (ridfld != null && !ridfld.isEmpty()) ? ridfld : lockedUpdateKey.get(dsName);
		if (key == null) {
			setResp(CicsResponse.INVREQ, 0);
			return;
		}
		if (!view.containsKey(key)) {
			setResp(CicsResponse.NOTFND, 0);
			return;
		}
		uowWrites.computeIfAbsent(dsName, k -> new LinkedHashMap<String, String>()).put(key, record == null ? "" : record);
		lockedUpdateKey.remove(dsName);
		setResp(CicsResponse.NORMAL, 0);
	}

	public void delete(String file, String ridfld) {
		String dsName = normName(file);
		NavigableMap<String, String> view = effectiveDatasetView(dsName);
		if (view == null) {
			setResp(CicsResponse.FILENOTFOUND, 1);
			return;
		}
		String key = (ridfld != null && !ridfld.isEmpty()) ? ridfld : lockedUpdateKey.get(dsName);
		if (key == null || !view.containsKey(key)) {
			setResp(CicsResponse.NOTFND, 0);
			return;
		}
		uowDeletes.computeIfAbsent(dsName, k -> new ArrayList<String>()).add(key);
		Map<String, String> staged = uowWrites.get(dsName);
		if (staged != null) staged.remove(key);
		lockedUpdateKey.remove(dsName);
		setResp(CicsResponse.NORMAL, 0);
	}

	public void startBr(String file, String ridfld, String reqid, boolean equal, boolean gteq) {
		String dsName = normName(file);
		NavigableMap<String, String> view = effectiveDatasetView(dsName);
		if (view == null) {
			setResp(CicsResponse.FILENOTFOUND, 1);
			return;
		}
		String key = ridfld == null ? "" : ridfld;
		String matched = (equal && !gteq) ? (view.containsKey(key) ? key : null) : view.ceilingKey(key);
		if (matched == null) {
			setResp(CicsResponse.NOTFND, 0);
			return;
		}
		String cid = dsName + ":" + (reqid == null ? "DEFAULT" : reqid.trim());
		cursors.put(cid, new BrowseCursor(dsName, matched));
		setResp(CicsResponse.NORMAL, 0);
	}

	public String readNext(String file, String reqid) {
		String dsName = normName(file);
		String cid = dsName + ":" + (reqid == null ? "DEFAULT" : reqid.trim());
		BrowseCursor cursor = cursors.get(cid);
		NavigableMap<String, String> view = effectiveDatasetView(dsName);
		if (cursor == null || view == null) {
			setResp(CicsResponse.INVREQ, 0);
			return null;
		}
		String nextKey = cursor.beforeFirst ? cursor.currentKey : view.higherKey(cursor.currentKey);
		cursor.beforeFirst = false;
		if (nextKey == null || !view.containsKey(nextKey)) {
			setResp(CicsResponse.ENDFILE, 0);
			return null;
		}
		cursor.currentKey = nextKey;
		setResp(CicsResponse.NORMAL, 0);
		return view.get(nextKey);
	}

	public String readPrev(String file, String reqid) {
		String dsName = normName(file);
		String cid = dsName + ":" + (reqid == null ? "DEFAULT" : reqid.trim());
		BrowseCursor cursor = cursors.get(cid);
		NavigableMap<String, String> view = effectiveDatasetView(dsName);
		if (cursor == null || view == null) {
			setResp(CicsResponse.INVREQ, 0);
			return null;
		}
		String prevKey = cursor.beforeFirst ? cursor.currentKey : view.lowerKey(cursor.currentKey);
		cursor.beforeFirst = false;
		if (prevKey == null || !view.containsKey(prevKey)) {
			setResp(CicsResponse.ENDFILE, 0);
			return null;
		}
		cursor.currentKey = prevKey;
		setResp(CicsResponse.NORMAL, 0);
		return view.get(prevKey);
	}

	public void endBr(String file, String reqid) {
		String dsName = normName(file);
		cursors.remove(dsName + ":" + (reqid == null ? "DEFAULT" : reqid.trim()));
		setResp(CicsResponse.NORMAL, 0);
	}

	// --- Program Control ---

	public void returnControl(String transid, String commarea) {
		syncpoint();
		this.nextTransid = transid == null ? null : normName(transid);
		this.nextCommarea = commarea;
		setResp(CicsResponse.NORMAL, 0);
		throw CicsControlFlowException.returnControl(this.nextTransid, commarea);
	}

	public void xctl(String program, String commarea) {
		syncpoint();
		this.nextProgram = normName(program);
		this.nextCommarea = commarea;
		setResp(CicsResponse.NORMAL, 0);
		throw CicsControlFlowException.xctl(this.nextProgram, commarea);
	}

	public String link(String program, String commarea) {
		String target = normName(program);
		Function<String, String> handler = LINK_REGISTRY.get(target);
		if (handler == null) {
			setResp(CicsResponse.PGMIDERR, 0);
			return commarea;
		}
		String result = handler.apply(commarea == null ? "" : commarea);
		setResp(CicsResponse.NORMAL, 0);
		return result;
	}

	public void abend(String abcode) {
		rollback();
		// The handler is cancelled while it runs, so an ABEND inside the abend routine ends the task.
		Runnable handler = abendHandler;
		abendHandler = null;
		if (handler != null) {
			handler.run();
		}
		throw CicsControlFlowException.abend(abcode);
	}

	/**
	 * After a command that failed without RESP or NOHANDLE: the routine of HANDLE CONDITION for that condition
	 * (or for ERROR) takes over, unwinding the code that raised it.
	 */
	public void dispatchCondition() {
		if (eibresp == CicsResponse.NORMAL) {
			return;
		}
		Runnable handler = conditionHandlers.get(conditionName(eibresp));
		if (handler == null) {
			handler = conditionHandlers.get("ERROR");
		}
		if (handler != null) {
			throw CicsControlFlowException.handlerJump(handler);
		}
	}

	private static String conditionName(int resp) {
		switch (resp) {
		case CicsResponse.EOF: return "EOF";
		case CicsResponse.FILENOTFOUND: return "FILENOTFOUND";
		case CicsResponse.NOTFND: return "NOTFND";
		case CicsResponse.DUPREC: return "DUPREC";
		case CicsResponse.DUPKEY: return "DUPKEY";
		case CicsResponse.INVREQ: return "INVREQ";
		case CicsResponse.IOERR: return "IOERR";
		case CicsResponse.NOSPACE: return "NOSPACE";
		case CicsResponse.NOTOPEN: return "NOTOPEN";
		case CicsResponse.ENDFILE: return "ENDFILE";
		case CicsResponse.ILLOGIC: return "ILLOGIC";
		case CicsResponse.LENGERR: return "LENGERR";
		case CicsResponse.QZERO: return "QZERO";
		case CicsResponse.ITEMERR: return "ITEMERR";
		case CicsResponse.PGMIDERR: return "PGMIDERR";
		case CicsResponse.TRANSIDERR: return "TRANSIDERR";
		case CicsResponse.ENDDATA: return "ENDDATA";
		case CicsResponse.MAPFAIL: return "MAPFAIL";
		case CicsResponse.QIDERR: return "QIDERR";
		case CicsResponse.DISABLED: return "DISABLED";
		case CicsResponse.LOCKED: return "LOCKED";
		default: return "ERROR";
		}
	}

	public void handleCondition(String condition, Runnable handler) {
		if (condition != null && handler != null) {
			conditionHandlers.put(condition.toUpperCase(Locale.ROOT), handler);
		}
		setResp(CicsResponse.NORMAL, 0);
	}

	public void ignoreCondition(String condition) {
		if (condition != null) {
			conditionHandlers.remove(condition.toUpperCase(Locale.ROOT));
		}
		setResp(CicsResponse.NORMAL, 0);
	}

	public void handleAid(String aid, Runnable handler) {
		if (aid != null && handler != null) {
			aidHandlers.put(aid.toUpperCase(Locale.ROOT), handler);
		}
		setResp(CicsResponse.NORMAL, 0);
	}

	public void handleAbend(Runnable handler) {
		this.abendHandler = handler;
		setResp(CicsResponse.NORMAL, 0);
	}

	// --- Terminal Integration ---

	public void sendMap(String map, String mapset, Object fromData, boolean erase, boolean dataOnly,
			boolean mapOnly, boolean freeKb, boolean alarm, boolean frset, Integer cursor) {
		screenOutputs.add(new ScreenOutput(normName(map), normName(mapset), fromData,
				erase, dataOnly, mapOnly, freeKb, alarm, frset, cursor));
		setResp(CicsResponse.NORMAL, 0);
	}

	public Object receiveMap(String map, String mapset) {
		String key = normName(map);
		if (!incomingScreenInputs.containsKey(key)) {
			setResp(CicsResponse.MAPFAIL, 0);
			return null;
		}
		setResp(CicsResponse.NORMAL, 0);
		return incomingScreenInputs.get(key);
	}

	public void sendText(String text, boolean erase) {
		screenOutputs.add(new ScreenOutput("TEXT", "", text, erase, false, false, false, false, false, null));
		setResp(CicsResponse.NORMAL, 0);
	}

	public void sendControl(boolean erase, boolean freeKb, boolean alarm, boolean frset, Integer cursor) {
		screenOutputs.add(new ScreenOutput("CONTROL", "", null, erase, false, false, freeKb, alarm, frset, cursor));
		setResp(CicsResponse.NORMAL, 0);
	}

	// --- Queues ---

	public void writeQ(String type, String queue, String data) {
		String qName = normName(queue);
		Map<String, List<String>> store = "TD".equalsIgnoreCase(type) ? tdQueues : tsQueues;
		store.computeIfAbsent(qName, k -> new ArrayList<String>()).add(data == null ? "" : data);
		if ("TD".equalsIgnoreCase(type)) {
			LOG.info("[CICS TDQ {}] {}", qName, data);
		}
		setResp(CicsResponse.NORMAL, 0);
	}

	public String readQ(String type, String queue, int itemIndex) {
		String qName = normName(queue);
		Map<String, List<String>> store = "TD".equalsIgnoreCase(type) ? tdQueues : tsQueues;
		List<String> items = store.get(qName);
		if (items == null) {
			setResp(CicsResponse.QIDERR, 0);
			return null;
		}
		int idx = "TD".equalsIgnoreCase(type) ? 0 : Math.max(0, itemIndex - 1);
		if (idx >= items.size()) {
			setResp("TD".equalsIgnoreCase(type) ? CicsResponse.QZERO : CicsResponse.ITEMERR, 0);
			return null;
		}
		setResp(CicsResponse.NORMAL, 0);
		return "TD".equalsIgnoreCase(type) ? items.remove(0) : items.get(idx);
	}

	public void deleteQ(String type, String queue) {
		String qName = normName(queue);
		Map<String, List<String>> store = "TD".equalsIgnoreCase(type) ? tdQueues : tsQueues;
		if (store.remove(qName) == null) {
			setResp(CicsResponse.QIDERR, 0);
			return;
		}
		setResp(CicsResponse.NORMAL, 0);
	}

	// --- Transaction & System Services ---

	public void syncpoint() {
		for (Map.Entry<String, Map<String, String>> e : uowWrites.entrySet()) {
			NavigableMap<String, String> ds = datasets.computeIfAbsent(e.getKey(), k -> new TreeMap<String, String>());
			ds.putAll(e.getValue());
		}
		for (Map.Entry<String, List<String>> e : uowDeletes.entrySet()) {
			NavigableMap<String, String> ds = datasets.get(e.getKey());
			if (ds != null) {
				for (String k : e.getValue()) {
					ds.remove(k);
				}
			}
		}
		uowWrites.clear();
		uowDeletes.clear();
		lockedUpdateKey.clear();
		setResp(CicsResponse.NORMAL, 0);
	}

	public void rollback() {
		uowWrites.clear();
		uowDeletes.clear();
		lockedUpdateKey.clear();
		setResp(CicsResponse.NORMAL, 0);
	}

	public BigDecimal askTime() {
		long cicsMs = System.currentTimeMillis() + EPOCH_1900_TO_1970_MS;
		setResp(CicsResponse.NORMAL, 0);
		return BigDecimal.valueOf(cicsMs);
	}

	public String formatTime(BigDecimal abstime, String pattern) {
		long epochMs = (abstime == null ? System.currentTimeMillis() : abstime.longValue() - EPOCH_1900_TO_1970_MS);
		LocalDateTime dt = LocalDateTime.ofInstant(Instant.ofEpochMilli(epochMs), ZoneOffset.UTC);
		setResp(CicsResponse.NORMAL, 0);
		return dt.format(DateTimeFormatter.ofPattern(pattern));
	}

	public String assignValue(String option) {
		setResp(CicsResponse.NORMAL, 0);
		if (option == null) return "";
		switch (option.toUpperCase(Locale.ROOT)) {
		case "APPLID": return applId;
		case "SYSID": return sysId;
		case "USERID": return userId;
		case "TRANID": return eibtrnid;
		case "PROGRAM": return currentProgram;
		case "INVOKINGPROG": return invokingProgram;
		default: return "";
		}
	}

	public void inquireProgram(String program) {
		String target = normName(program);
		if (LINK_REGISTRY.containsKey(target)) {
			setResp(CicsResponse.NORMAL, 0);
		} else {
			setResp(CicsResponse.PGMIDERR, 0);
		}
	}
}
