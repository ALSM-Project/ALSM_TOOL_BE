package com.res.cobol.cics;

import java.util.ArrayList;
import java.util.List;
import java.util.Locale;
import java.util.Map;
import java.util.regex.Matcher;
import java.util.regex.Pattern;

import com.res.java.lib.CobolSymbol;
import com.res.java.translation.symbol.SymbolConstants;
import com.res.java.translation.symbol.SymbolProperties;
import com.res.java.translation.symbol.SymbolTable;
import com.res.java.util.NameUtil;

/**
 * Generates typed Java statements against jp.co.alsm.cics.CicsRuntime for preserved CICS commands,
 * using the program's SymbolTable so COBOL variables, literals, RESP/RESP2, and EIB fields map
 * directly to the generated Model.
 */
public final class CicsCodeGenerator {

	private static final String RUNTIME = "jp.co.alsm.cics.CicsRuntime.current()";
	private static final Pattern SUBSCRIPTED = Pattern.compile("^([A-Za-z0-9][A-Za-z0-9-]*)\\s*\\(([^)]+)\\)$");
	private static final Pattern LITERAL = Pattern.compile("^(?:'([^']*)'|\"([^\"]*)\"|([+-]?\\d+))$");

	private CicsCodeGenerator() {
	}

	public static void generate(CicsCommand cmd, List<String> out) {
		if (cmd == null) {
			return;
		}
		out.add("// EXEC CICS " + cmd.getRawVerb() + " (line " + cmd.getSourceLine() + ")");
		switch (cmd.getOperation()) {
		case READ:
			emitRead(cmd, out);
			break;
		case WRITE:
			emitWrite(cmd, out);
			break;
		case REWRITE:
			emitRewrite(cmd, out);
			break;
		case DELETE:
			emitDelete(cmd, out);
			break;
		case STARTBR:
			emitStartBr(cmd, out);
			break;
		case READNEXT:
			emitReadBrowse(cmd, out, true);
			break;
		case READPREV:
			emitReadBrowse(cmd, out, false);
			break;
		case ENDBR:
			emitEndBr(cmd, out);
			break;
		case RETURN:
			emitReturn(cmd, out);
			break;
		case XCTL:
			emitXctl(cmd, out);
			break;
		case LINK:
			emitLink(cmd, out);
			break;
		case ABEND:
			emitAbend(cmd, out);
			break;
		case HANDLE_CONDITION:
			emitHandleCondition(cmd, out);
			break;
		case HANDLE_ABEND:
			emitHandleAbend(cmd, out);
			break;
		case HANDLE_AID:
			emitHandleAid(cmd, out);
			break;
		case IGNORE_CONDITION:
			emitIgnoreCondition(cmd, out);
			break;
		case SEND_MAP:
			emitSendMap(cmd, out);
			break;
		case RECEIVE_MAP:
			emitReceiveMap(cmd, out);
			break;
		case SEND_TEXT:
			emitSendText(cmd, out);
			break;
		case SEND_CONTROL:
			emitSendControl(cmd, out);
			break;
		case WRITEQ:
			emitWriteQ(cmd, out);
			break;
		case READQ:
			emitReadQ(cmd, out);
			break;
		case DELETEQ:
			emitDeleteQ(cmd, out);
			break;
		case SYNCPOINT:
			out.add(RUNTIME + ".syncpoint();");
			cmd.setSupportLevel(CicsCommand.SupportLevel.SUPPORTED);
			break;
		case ROLLBACK:
			out.add(RUNTIME + ".rollback();");
			cmd.setSupportLevel(CicsCommand.SupportLevel.SUPPORTED);
			break;
		case ASKTIME:
			emitAskTime(cmd, out);
			break;
		case FORMATTIME:
			emitFormatTime(cmd, out);
			break;
		case ASSIGN:
			emitAssign(cmd, out);
			break;
		case INQUIRE:
			emitInquire(cmd, out);
			break;
		case LOAD:
			emitLoad(cmd, out);
			break;
		default:
			cmd.setSupportLevel(CicsCommand.SupportLevel.UNSUPPORTED);
			cmd.setSupportNote("CICS operation '" + cmd.getRawVerb() + "' is not yet implemented.");
			out.add("// UNSUPPORTED CICS: " + cmd.getRawVerb());
			break;
		}
		emitRespSync(cmd, out);
		// A failing command without RESP or NOHANDLE goes to the label of its HANDLE CONDITION (or ERROR).
		if (CicsCommandRegistry.currentProgramUsesHandlers() && cmd.getResp() == null && !cmd.isNoHandle()
				&& cmd.getOperation() != CicsCommand.OperationType.HANDLE_CONDITION
				&& cmd.getOperation() != CicsCommand.OperationType.HANDLE_ABEND
				&& cmd.getOperation() != CicsCommand.OperationType.HANDLE_AID
				&& cmd.getOperation() != CicsCommand.OperationType.IGNORE_CONDITION
				&& cmd.getOperation() != CicsCommand.OperationType.RETURN
				&& cmd.getOperation() != CicsCommand.OperationType.XCTL
				&& cmd.getOperation() != CicsCommand.OperationType.ABEND) {
			out.add(RUNTIME + ".dispatchCondition();");
		}
	}

	private static void emitRead(CicsCommand cmd, List<String> out) {
		String file = stringExpr(cmd.getFile(), "\"\"");
		String rid = stringExpr(cmd.getRidfld(), "\"\"");
		boolean update = cmd.isUpdate();
		boolean equal = cmd.isEqual() || !cmd.isGteq();
		boolean gteq = cmd.isGteq();
		String recVar = "_cicsRec" + cmd.getId();
		out.add("String " + recVar + " = " + RUNTIME + ".read(" + file + ", " + rid + ", " + update + ", " + equal + ", " + gteq + ");");
		String intoTarget = cmd.getInto();
		if (intoTarget != null) {
			emitAssignString(intoTarget, recVar, out, true);
		}
		cmd.setSupportLevel(CicsCommand.SupportLevel.SUPPORTED);
	}

	private static void emitWrite(CicsCommand cmd, List<String> out) {
		String file = stringExpr(cmd.getFile(), "\"\"");
		String rid = stringExpr(cmd.getRidfld(), "\"\"");
		String from = stringExpr(cmd.getFrom(), "\"\"");
		out.add(RUNTIME + ".write(" + file + ", " + rid + ", " + from + ");");
		cmd.setSupportLevel(CicsCommand.SupportLevel.SUPPORTED);
	}

	private static void emitRewrite(CicsCommand cmd, List<String> out) {
		String file = stringExpr(cmd.getFile(), "\"\"");
		String rid = stringExpr(cmd.getRidfld(), "null");
		String from = stringExpr(cmd.getFrom(), "\"\"");
		out.add(RUNTIME + ".rewrite(" + file + ", " + rid + ", " + from + ");");
		cmd.setSupportLevel(CicsCommand.SupportLevel.SUPPORTED);
	}

	private static void emitDelete(CicsCommand cmd, List<String> out) {
		String file = stringExpr(cmd.getFile(), "\"\"");
		String rid = stringExpr(cmd.getRidfld(), "null");
		out.add(RUNTIME + ".delete(" + file + ", " + rid + ");");
		cmd.setSupportLevel(CicsCommand.SupportLevel.SUPPORTED);
	}

	private static void emitStartBr(CicsCommand cmd, List<String> out) {
		String file = stringExpr(cmd.getFile(), "\"\"");
		String rid = stringExpr(cmd.getRidfld(), "\"\"");
		String reqid = stringExpr(cmd.getReqid(), "null");
		boolean equal = cmd.isEqual();
		boolean gteq = cmd.isGteq() || !equal;
		out.add(RUNTIME + ".startBr(" + file + ", " + rid + ", " + reqid + ", " + equal + ", " + gteq + ");");
		cmd.setSupportLevel(CicsCommand.SupportLevel.SUPPORTED);
	}

	private static void emitReadBrowse(CicsCommand cmd, List<String> out, boolean forward) {
		String file = stringExpr(cmd.getFile(), "\"\"");
		String reqid = stringExpr(cmd.getReqid(), "null");
		String recVar = "_cicsRec" + cmd.getId();
		out.add("String " + recVar + " = " + RUNTIME + "." + (forward ? "readNext" : "readPrev") + "(" + file + ", " + reqid + ");");
		String intoTarget = cmd.getInto();
		if (intoTarget != null) {
			emitAssignString(intoTarget, recVar, out, true);
		}
		cmd.setSupportLevel(CicsCommand.SupportLevel.SUPPORTED);
	}

	private static void emitEndBr(CicsCommand cmd, List<String> out) {
		String file = stringExpr(cmd.getFile(), "\"\"");
		String reqid = stringExpr(cmd.getReqid(), "null");
		out.add(RUNTIME + ".endBr(" + file + ", " + reqid + ");");
		cmd.setSupportLevel(CicsCommand.SupportLevel.SUPPORTED);
	}

	private static void emitReturn(CicsCommand cmd, List<String> out) {
		String transid = stringExpr(cmd.getTransid(), "null");
		String commarea = stringExpr(cmd.getCommarea(), "null");
		out.add(RUNTIME + ".returnControl(" + transid + ", " + commarea + ");");
		cmd.setSupportLevel(CicsCommand.SupportLevel.SUPPORTED);
	}

	private static void emitXctl(CicsCommand cmd, List<String> out) {
		String program = stringExpr(cmd.getProgram(), "\"\"");
		String commarea = stringExpr(cmd.getCommarea(), "null");
		out.add(RUNTIME + ".xctl(" + program + ", " + commarea + ");");
		cmd.setSupportLevel(CicsCommand.SupportLevel.SUPPORTED);
	}

	private static void emitLink(CicsCommand cmd, List<String> out) {
		String program = stringExpr(cmd.getProgram(), "\"\"");
		String commareaExpr = stringExpr(cmd.getCommarea(), "\"\"");
		String resVar = "_cicsLink" + cmd.getId();
		out.add("String " + resVar + " = " + RUNTIME + ".link(" + program + ", " + commareaExpr + ");");
		if (cmd.getCommarea() != null) {
			emitAssignString(cmd.getCommarea(), resVar, out, false);
		}
		cmd.setSupportLevel(CicsCommand.SupportLevel.SUPPORTED);
	}

	private static void emitAbend(CicsCommand cmd, List<String> out) {
		String abcode = stringExpr(cmd.getAbcode(), "\"ABND\"");
		out.add(RUNTIME + ".abend(" + abcode + ");");
		cmd.setSupportLevel(CicsCommand.SupportLevel.SUPPORTED);
	}

	/** A COBOL paragraph name as the Java code that runs from it to the end of the program (GO TO semantics). */
	private static String runFrom(String label) {
		SymbolProperties paragraph = label == null ? null
				: SymbolTable.getScope().lookup(label.trim(), SymbolConstants.PARAGRAPH);
		return paragraph == null ? null : "() -> perform__(P__" + paragraph.getJavaName1() + ", P__END__)";
	}

	private static void emitHandleCondition(CicsCommand cmd, List<String> out) {
		for (Map.Entry<String, String> e : cmd.getOptions().entrySet()) {
			String key = e.getKey().toUpperCase(Locale.ROOT);
			if ("RESP".equals(key) || "RESP2".equals(key)) continue;
			String label = e.getValue();
			// HANDLE CONDITION NOTFND (no label) leaves the condition unhandled again.
			String handler = label == null || label.trim().isEmpty() ? null : runFrom(label);
			if (handler != null) {
				out.add(RUNTIME + ".handleCondition(\"" + key + "\", " + handler + ");");
			} else {
				out.add(RUNTIME + ".ignoreCondition(\"" + key + "\");");
			}
		}
		cmd.setSupportLevel(CicsCommand.SupportLevel.SUPPORTED);
	}

	private static void emitHandleAbend(CicsCommand cmd, List<String> out) {
		String handler = cmd.hasFlag("CANCEL") || cmd.hasFlag("RESET") ? null : runFrom(cmd.getOption("LABEL"));
		if (handler != null) {
			out.add(RUNTIME + ".handleAbend(" + handler + ");");
			cmd.setSupportLevel(CicsCommand.SupportLevel.SUPPORTED);
		} else if (cmd.hasFlag("CANCEL") || cmd.hasFlag("RESET")) {
			out.add(RUNTIME + ".handleAbend(null);");
			cmd.setSupportLevel(CicsCommand.SupportLevel.SUPPORTED);
		} else {
			out.add("// UNSUPPORTED CICS: HANDLE ABEND PROGRAM(...)");
			cmd.setSupportLevel(CicsCommand.SupportLevel.UNSUPPORTED);
			cmd.setSupportNote("HANDLE ABEND PROGRAM(...) transfers to another program, which is not supported.");
		}
	}

	private static void emitHandleAid(CicsCommand cmd, List<String> out) {
		for (Map.Entry<String, String> e : cmd.getOptions().entrySet()) {
			out.add(RUNTIME + ".handleAid(\"" + e.getKey() + "\", () -> {});");
		}
		cmd.setSupportLevel(CicsCommand.SupportLevel.PARTIAL);
		cmd.setSupportNote("HANDLE AID registered; AID routing handled via EIBAID dispatch.");
	}

	private static void emitIgnoreCondition(CicsCommand cmd, List<String> out) {
		for (String flag : cmd.getFlags()) {
			if (!"IGNORE".equals(flag) && !"CONDITION".equals(flag)) {
				out.add(RUNTIME + ".ignoreCondition(\"" + flag + "\");");
			}
		}
		cmd.setSupportLevel(CicsCommand.SupportLevel.SUPPORTED);
	}

	private static void emitSendMap(CicsCommand cmd, List<String> out) {
		String map = stringExpr(cmd.getMap(), "\"\"");
		String mapset = stringExpr(cmd.getMapset(), "\"\"");
		String from = cmd.getFrom() != null ? exprOf(cmd.getFrom()) : "null";
		String cursor = cmd.getCursor() != null ? intExpr(cmd.getCursor()) : "null";
		out.add(RUNTIME + ".sendMap(" + map + ", " + mapset + ", " + from + ", "
				+ cmd.isErase() + ", " + cmd.isDataOnly() + ", " + cmd.isMapOnly() + ", "
				+ cmd.isFreeKb() + ", " + cmd.isAlarm() + ", " + cmd.isFrset() + ", " + cursor + ");");
		cmd.setSupportLevel(CicsCommand.SupportLevel.SUPPORTED);
	}

	private static void emitReceiveMap(CicsCommand cmd, List<String> out) {
		String map = stringExpr(cmd.getMap(), "\"\"");
		String mapset = stringExpr(cmd.getMapset(), "\"\"");
		String recVar = "_cicsMap" + cmd.getId();
		out.add("Object " + recVar + " = " + RUNTIME + ".receiveMap(" + map + ", " + mapset + ");");
		String received = "(" + recVar + " == null ? null : String.valueOf(" + recVar + "))";
		if (cmd.getInto() != null) {
			emitAssignString(cmd.getInto(), received, out, true);
		} else if (cmd.getMap() != null) {
			// RECEIVE MAP('COSGN0A') without INTO fills the symbolic input map, which the BMS compiler names
			// after the map with an I (COSGN0AI).
			String symbolicMap = stripQuotes(cmd.getMap(), "") + "I";
			if (!symbolicMap.equals("I") && lookup(symbolicMap) != null) {
				emitAssignString(symbolicMap, received, out, true);
			}
		}
		cmd.setSupportLevel(CicsCommand.SupportLevel.SUPPORTED);
	}

	private static void emitSendText(CicsCommand cmd, List<String> out) {
		String from = stringExpr(cmd.getFrom(), "\"\"");
		out.add(RUNTIME + ".sendText(" + from + ", " + cmd.isErase() + ");");
		cmd.setSupportLevel(CicsCommand.SupportLevel.SUPPORTED);
	}

	private static void emitSendControl(CicsCommand cmd, List<String> out) {
		String cursor = cmd.getCursor() != null ? intExpr(cmd.getCursor()) : "null";
		out.add(RUNTIME + ".sendControl(" + cmd.isErase() + ", " + cmd.isFreeKb() + ", "
				+ cmd.isAlarm() + ", " + cmd.isFrset() + ", " + cursor + ");");
		cmd.setSupportLevel(CicsCommand.SupportLevel.SUPPORTED);
	}

	private static void emitWriteQ(CicsCommand cmd, List<String> out) {
		String qtype = "\"" + cmd.getQueueType() + "\"";
		String queue = stringExpr(cmd.getQueue(), "\"\"");
		String from = stringExpr(cmd.getFrom(), "\"\"");
		out.add(RUNTIME + ".writeQ(" + qtype + ", " + queue + ", " + from + ");");
		cmd.setSupportLevel(CicsCommand.SupportLevel.SUPPORTED);
	}

	private static void emitReadQ(CicsCommand cmd, List<String> out) {
		String qtype = "\"" + cmd.getQueueType() + "\"";
		String queue = stringExpr(cmd.getQueue(), "\"\"");
		String item = cmd.getOption("ITEM") != null ? intExpr(cmd.getOption("ITEM")) : "1";
		String recVar = "_cicsQ" + cmd.getId();
		out.add("String " + recVar + " = " + RUNTIME + ".readQ(" + qtype + ", " + queue + ", " + item + ");");
		if (cmd.getInto() != null) {
			emitAssignString(cmd.getInto(), recVar, out, true);
		}
		cmd.setSupportLevel(CicsCommand.SupportLevel.SUPPORTED);
	}

	private static void emitDeleteQ(CicsCommand cmd, List<String> out) {
		String qtype = "\"" + cmd.getQueueType() + "\"";
		String queue = stringExpr(cmd.getQueue(), "\"\"");
		out.add(RUNTIME + ".deleteQ(" + qtype + ", " + queue + ");");
		cmd.setSupportLevel(CicsCommand.SupportLevel.SUPPORTED);
	}

	private static void emitAskTime(CicsCommand cmd, List<String> out) {
		String abstime = cmd.getAbsTime();
		if (abstime != null) {
			emitAssignBigDecimal(abstime, RUNTIME + ".askTime()", out);
		} else {
			out.add(RUNTIME + ".askTime();");
		}
		cmd.setSupportLevel(CicsCommand.SupportLevel.SUPPORTED);
	}

	/** DATESEP('-') is the separator; a bare DATESEP means '/', and no DATESEP means no separator at all. */
	private static String dateSeparator(CicsCommand cmd) {
		String value = cmd.getOption("DATESEP");
		if (value != null && !value.trim().isEmpty()) return stripQuotes(value, "/");
		return cmd.hasFlag("DATESEP") || value != null ? "/" : "";
	}

	private static String timeSeparator(CicsCommand cmd) {
		String value = cmd.getOption("TIMESEP");
		if (value != null && !value.trim().isEmpty()) return stripQuotes(value, ":");
		return cmd.hasFlag("TIMESEP") || value != null ? ":" : "";
	}

	private static void emitFormatTime(CicsCommand cmd, List<String> out) {
		String abstime = cmd.getAbsTime() != null ? "new java.math.BigDecimal(String.valueOf(" + exprOf(cmd.getAbsTime()) + "))" : "null";
		String sep = dateSeparator(cmd);
		// Every date option the command names is filled: FORMATTIME ... YYYYMMDD(D) DATESEP('-') TIME(T) TIMESEP.
		String[][] dates = {
			{ "MMDDYY", "MM" + sep + "dd" + sep + "yy" },
			{ "MMDDYYYY", "MM" + sep + "dd" + sep + "yyyy" },
			{ "DDMMYY", "dd" + sep + "MM" + sep + "yy" },
			{ "DDMMYYYY", "dd" + sep + "MM" + sep + "yyyy" },
			{ "YYMMDD", "yy" + sep + "MM" + sep + "dd" },
			{ "YYYYMMDD", "yyyy" + sep + "MM" + sep + "dd" },
			{ "YYDDD", "yyDDD" },
			{ "YYYYDDD", "yyyyDDD" },
			{ "YEAR", "yyyy" },
			{ "MONTHOFYEAR", "M" },
			{ "DAYOFMONTH", "d" },
		};
		for (String[] date : dates) {
			if (cmd.getOption(date[0]) != null) {
				emitAssignString(cmd.getOption(date[0]), RUNTIME + ".formatTime(" + abstime + ", \"" + date[1] + "\")", out, false);
			}
		}
		if (cmd.getOption("TIME") != null) {
			String tsep = timeSeparator(cmd);
			emitAssignString(cmd.getOption("TIME"), RUNTIME + ".formatTime(" + abstime + ", \"HH" + tsep + "mm" + tsep + "ss\")", out, false);
		}
		cmd.setSupportLevel(CicsCommand.SupportLevel.SUPPORTED);
	}

	private static void emitAssign(CicsCommand cmd, List<String> out) {
		for (Map.Entry<String, String> e : cmd.getOptions().entrySet()) {
			String key = e.getKey().toUpperCase(Locale.ROOT);
			if ("RESP".equals(key) || "RESP2".equals(key)) continue;
			emitAssignString(e.getValue(), RUNTIME + ".assignValue(\"" + key + "\")", out, false);
		}
		cmd.setSupportLevel(CicsCommand.SupportLevel.SUPPORTED);
	}

	private static void emitInquire(CicsCommand cmd, List<String> out) {
		if (cmd.getProgram() != null) {
			out.add(RUNTIME + ".inquireProgram(" + stringExpr(cmd.getProgram(), "\"\"") + ");");
			cmd.setSupportLevel(CicsCommand.SupportLevel.SUPPORTED);
		} else {
			out.add("// INQUIRE " + cmd.getRawVerb());
			cmd.setSupportLevel(CicsCommand.SupportLevel.PARTIAL);
			cmd.setSupportNote("Only INQUIRE PROGRAM is mapped; other INQUIRE targets keep EIBRESP=NORMAL.");
		}
	}

	private static void emitLoad(CicsCommand cmd, List<String> out) {
		out.add("// CICS LOAD PROGRAM(" + stringExpr(cmd.getProgram(), "\"\"") + ")");
		cmd.setSupportLevel(CicsCommand.SupportLevel.PARTIAL);
		cmd.setSupportNote("Dynamic program table LOAD is a no-op unless registered.");
	}

	private static void emitRespSync(CicsCommand cmd, List<String> out) {
		if (cmd.getResp() != null) {
			emitAssignInt(cmd.getResp(), RUNTIME + ".getEibresp()", out);
		}
		if (cmd.getResp2() != null) {
			emitAssignInt(cmd.getResp2(), RUNTIME + ".getEibresp2()", out);
		}
		SymbolProperties eibresp = lookup("EIBRESP");
		if (eibresp != null) {
			out.add(NameUtil.getJavaName(eibresp, true).replace("%0", RUNTIME + ".getEibresp()") + ";");
		}
		SymbolProperties eibresp2 = lookup("EIBRESP2");
		if (eibresp2 != null) {
			out.add(NameUtil.getJavaName(eibresp2, true).replace("%0", RUNTIME + ".getEibresp2()") + ";");
		}
	}

	private static String stringExpr(String raw, String fallback) {
		if (raw == null || raw.trim().isEmpty()) {
			return fallback;
		}
		String t = raw.trim();
		Matcher lit = LITERAL.matcher(t);
		if (lit.matches()) {
			String s = lit.group(1) != null ? lit.group(1) : (lit.group(2) != null ? lit.group(2) : lit.group(3));
			return "\"" + s.replace("\\", "\\\\").replace("\"", "\\\"") + "\"";
		}
		// A key or name held in an unsigned DISPLAY numeric item (RIDFLD(ACCT-ID), PIC 9(11)) is its stored digits,
		// leading zeros included; the numeric getter would give 123 for 00000000123.
		String baseName = t.toUpperCase(Locale.ROOT).contains(" OF ") ? t.split("(?i)\\s+OF\\s+")[0].trim() : t;
		SymbolProperties sym = SUBSCRIPTED.matcher(baseName).matches() ? null : lookup(baseName);
		if (sym != null && !sym.isOccurs() && !sym.isAParentInOccurs()
				&& sym.getDataUsage() == com.res.java.lib.CobolSymbol.DISPLAY && sym.getPictureString() != null
				&& sym.getPictureString().matches("(?i)9+(\\(\\d+\\))?")) {
			String accessor = NameUtil.getJavaName(sym, false);
			if (accessor.matches("(?s).*\\.get[A-Za-z0-9_]+\\(\\)")) {
				return accessor.replaceAll("\\(\\)$", "Raw()");
			}
		}
		return "String.valueOf(" + exprOf(t) + ")";
	}

	private static String intExpr(String raw) {
		if (raw == null || raw.trim().isEmpty()) return "0";
		String t = raw.trim();
		if (t.matches("[+-]?\\d+")) return t;
		return "jp.co.alsm.helper.FieldFormat.parseInt(String.valueOf(" + exprOf(t) + "))";
	}

	private static String exprOf(String raw) {
		if (raw == null) return "null";
		String t = raw.trim();
		Matcher lit = LITERAL.matcher(t);
		if (lit.matches()) {
			if (lit.group(1) != null) return "\"" + lit.group(1).replace("\"", "\\\"") + "\"";
			if (lit.group(2) != null) return "\"" + lit.group(2).replace("\"", "\\\"") + "\"";
			return lit.group(3);
		}
		if (t.toUpperCase(Locale.ROOT).startsWith("LENGTH OF ")) {
			String target = t.substring("LENGTH OF ".length()).trim();
			SymbolProperties sym = lookup(target);
			return sym != null ? String.valueOf(sym.getLength()) : "0";
		}
		// Strip OF qualification if present (e.g. X OF Y)
		String baseName = t.toUpperCase(Locale.ROOT).contains(" OF ")
				? t.split("(?i)\\s+OF\\s+")[0].trim()
				: t;
		Matcher sub = SUBSCRIPTED.matcher(baseName);
		if (sub.matches()) {
			SymbolProperties sym = lookup(sub.group(1));
			if (sym != null) {
				String idx = intExpr(sub.group(2));
				String accessor = NameUtil.getJavaName(sym, false);
				int lastParens = accessor.lastIndexOf("()");
				if (lastParens >= 0) {
					return accessor.substring(0, lastParens) + "(" + idx + " - 1)" + accessor.substring(lastParens + 2);
				}
				return accessor.replace("()", "(" + idx + " - 1)");
			}
		}
		SymbolProperties sym = lookup(baseName);
		if (sym != null) {
			return NameUtil.getJavaName(sym, false);
		}
		return "\"" + t.replace("\"", "\\\"") + "\"";
	}

	private static void emitAssignString(String cobolTarget, String javaValueExpr, List<String> out, boolean nullCheck) {
		String baseName = cobolTarget.toUpperCase(Locale.ROOT).contains(" OF ")
				? cobolTarget.split("(?i)\\s+OF\\s+")[0].trim()
				: cobolTarget.trim();
		SymbolProperties sym = lookup(baseName);
		if (sym == null) return;
		String setter = NameUtil.getJavaName(sym, true);
		String stmt = setter.replace("%0", javaValueExpr) + ";";
		if (nullCheck) {
			out.add("if (" + javaValueExpr + " != null) " + stmt);
		} else {
			out.add(stmt);
		}
	}

	private static void emitAssignInt(String cobolTarget, String javaIntExpr, List<String> out) {
		SymbolProperties sym = lookup(cobolTarget.trim());
		if (sym == null) return;
		out.add(NameUtil.getJavaName(sym, true).replace("%0", javaIntExpr) + ";");
	}

	private static void emitAssignBigDecimal(String cobolTarget, String javaBdExpr, List<String> out) {
		SymbolProperties sym = lookup(cobolTarget.trim());
		if (sym == null) return;
		out.add(NameUtil.getJavaName(sym, true).replace("%0", javaBdExpr) + ";");
	}

	private static SymbolProperties lookup(String cobolName) {
		if (cobolName == null || cobolName.isEmpty()) return null;
		return SymbolTable.getScope().lookup(cobolName.trim(), SymbolConstants.DATA);
	}

	private static String stripQuotes(String raw, String fallback) {
		if (raw == null || raw.trim().isEmpty()) return fallback;
		return raw.trim().replaceAll("^['\"]|['\"]$", "");
	}
}
