package com.res.cobol.cics;

import java.util.Collections;
import java.util.LinkedHashMap;
import java.util.LinkedHashSet;
import java.util.Map;
import java.util.Set;

/**
 * Typed representation of an EXEC CICS ... END-EXEC command extracted before normalization.
 * Preserves the original source, location, operation type, and all semantic options/flags
 * (FILE/DATASET, RIDFLD, KEYLENGTH, INTO, FROM, LENGTH, RESP, RESP2, NOHANDLE, MAP, MAPSET,
 * PROGRAM, TRANSID, COMMAREA, etc.) so CicsCodeGenerator can emit real Java implementations.
 */
public final class CicsCommand {

	public enum OperationType {
		READ,
		WRITE,
		REWRITE,
		DELETE,
		STARTBR,
		READNEXT,
		READPREV,
		ENDBR,
		RETURN,
		XCTL,
		LINK,
		LOAD,
		SEND_MAP,
		SEND_TEXT,
		SEND_CONTROL,
		RECEIVE_MAP,
		READQ,
		WRITEQ,
		DELETEQ,
		SYNCPOINT,
		ROLLBACK,
		ASSIGN,
		ASKTIME,
		FORMATTIME,
		HANDLE_CONDITION,
		HANDLE_ABEND,
		HANDLE_AID,
		IGNORE_CONDITION,
		ABEND,
		INQUIRE,
		ADDRESS,
		START,
		RETRIEVE,
		UNKNOWN
	}

	public enum SupportLevel {
		SUPPORTED,
		PARTIAL,
		UNSUPPORTED
	}

	private final String id;
	private final OperationType operation;
	private final String rawVerb;
	private final int sourceLine;
	private final String originalSource;
	private final Map<String, String> options;
	private final Set<String> flags;
	private SupportLevel supportLevel = SupportLevel.SUPPORTED;
	private String supportNote;

	public CicsCommand(
			String id,
			OperationType operation,
			String rawVerb,
			int sourceLine,
			String originalSource,
			Map<String, String> options,
			Set<String> flags) {
		this.id = id;
		this.operation = operation;
		this.rawVerb = rawVerb;
		this.sourceLine = sourceLine;
		this.originalSource = originalSource;
		this.options = Collections.unmodifiableMap(new LinkedHashMap<String, String>(options));
		this.flags = Collections.unmodifiableSet(new LinkedHashSet<String>(flags));
	}

	public String getId() { return id; }
	public OperationType getOperation() { return operation; }
	public String getRawVerb() { return rawVerb; }
	public int getSourceLine() { return sourceLine; }
	public String getOriginalSource() { return originalSource; }
	public Map<String, String> getOptions() { return options; }
	public Set<String> getFlags() { return flags; }

	public SupportLevel getSupportLevel() { return supportLevel; }
	public void setSupportLevel(SupportLevel supportLevel) { this.supportLevel = supportLevel; }
	public String getSupportNote() { return supportNote; }
	public void setSupportNote(String supportNote) { this.supportNote = supportNote; }

	public boolean hasFlag(String name) {
		return flags.contains(name.toUpperCase());
	}

	public String getOption(String name) {
		return options.get(name.toUpperCase());
	}

	public boolean hasOption(String name) {
		return options.containsKey(name.toUpperCase());
	}

	public String getFile() {
		String f = getOption("FILE");
		return f != null ? f : getOption("DATASET");
	}

	public String getRidfld() { return getOption("RIDFLD"); }
	public String getKeylength() { return getOption("KEYLENGTH"); }
	public String getInto() { return getOption("INTO"); }
	public String getFrom() { return getOption("FROM"); }
	public String getSet() { return getOption("SET"); }
	public String getLength() { return getOption("LENGTH"); }
	public String getResp() { return getOption("RESP"); }
	public String getResp2() { return getOption("RESP2"); }
	public boolean isNoHandle() { return hasFlag("NOHANDLE"); }
	public boolean isUpdate() { return hasFlag("UPDATE"); }
	public boolean isEqual() { return hasFlag("EQUAL"); }
	public boolean isGteq() { return hasFlag("GTEQ"); }
	public boolean isRba() { return hasFlag("RBA"); }
	public boolean isRrn() { return hasFlag("RRN"); }

	public String getMap() { return getOption("MAP"); }
	public String getMapset() { return getOption("MAPSET"); }
	public boolean isErase() { return hasFlag("ERASE"); }
	public boolean isEraseAup() { return hasFlag("ERASEAUP"); }
	public boolean isDataOnly() { return hasFlag("DATAONLY"); }
	public boolean isMapOnly() { return hasFlag("MAPONLY"); }
	public boolean isFreeKb() { return hasFlag("FREEKB"); }
	public boolean isAlarm() { return hasFlag("ALARM"); }
	public boolean isFrset() { return hasFlag("FRSET"); }
	public String getCursor() { return getOption("CURSOR"); }
	public boolean hasCursorFlag() { return hasFlag("CURSOR") || hasOption("CURSOR"); }

	public String getProgram() { return getOption("PROGRAM"); }
	public String getTransid() { return getOption("TRANSID"); }
	public String getCommarea() { return getOption("COMMAREA"); }
	public String getReqid() { return getOption("REQID"); }
	public String getSysid() { return getOption("SYSID"); }
	public String getAbcode() { return getOption("ABCODE"); }
	public boolean isImmediate() { return hasFlag("IMMEDIATE"); }
	public boolean isRollbackFlag() { return hasFlag("ROLLBACK"); }

	public String getQueue() {
		String q = getOption("QUEUE");
		return q != null ? q : getOption("QNAME");
	}

	public String getQueueType() {
		if (hasFlag("TD")) return "TD";
		if (hasFlag("TS")) return "TS";
		return "TS";
	}

	public String getNumitems() { return getOption("NUMITEMS"); }
	public String getAbsTime() { return getOption("ABSTIME"); }
}
