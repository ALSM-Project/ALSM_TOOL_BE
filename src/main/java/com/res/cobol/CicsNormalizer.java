package com.res.cobol;

import com.res.cobol.cics.CicsCommand;
import com.res.cobol.cics.CicsCommandRegistry;
import java.util.ArrayList;
import java.util.Arrays;
import java.util.Collections;
import java.util.HashMap;
import java.util.HashSet;
import java.util.LinkedHashMap;
import java.util.LinkedHashSet;
import java.util.List;
import java.util.Locale;
import java.util.Map;
import java.util.Set;
import java.util.TreeMap;
import java.util.regex.Matcher;
import java.util.regex.Pattern;

/**
 * Rewrites EXEC CICS blocks of fixed-format COBOL into the narrow dialect the parser accepts, and
 * smooths a few other constructs it rejects, so CICS programs convert instead of failing on the
 * first syntax error. Java port of the backend's cics-source-normalizer.ts, so a project converted
 * with -project gets the same treatment as an upload through the platform.
 *
 * <p>The grammar wants every option of a command in one fixed order, each argument a single name
 * or literal, and knows only part of CICS. The rewrite is lossy by necessity: RESP/RESP2/NOHANDLE
 * are dropped (DFHRESP(x) becomes its numeric code), complex arguments are moved into temps, and
 * commands the grammar lacks (STARTBR, READNEXT, WRITE, ASKTIME, RETRIEVE ...) become CONTINUE.
 * The original block stays in the source as a comment and every change is listed.
 */
public final class CicsNormalizer {

	/** One change made to the source; line is 1-based in the original. */
	public static final class Change {
		public final String kind;
		public final int line;
		public final String detail;

		Change(String kind, int line, String detail) {
			this.kind = kind;
			this.line = line;
			this.detail = detail;
		}
	}

	/** Normalized source of one file. */
	public static final class Result {
		public final String source;
		public final List<Change> changes;
		public final boolean needsSupportCopybook;
		public final Map<String, String> hoists;
		public final List<CicsCommand> cicsCommands;

		Result(String source, List<Change> changes, boolean needsSupportCopybook, Map<String, String> hoists,
				List<CicsCommand> cicsCommands) {
			this.source = source;
			this.changes = changes;
			this.needsSupportCopybook = needsSupportCopybook;
			this.hoists = hoists;
			this.cicsCommands = cicsCommands == null ? Collections.<CicsCommand>emptyList()
					: Collections.unmodifiableList(new ArrayList<CicsCommand>(cicsCommands));
		}
	}

	public static final String SUPPORT_COPYBOOK_NAME = "ALSMCICS";

	private enum Arg {
		NONE, WORD_OR_LITERAL, WORD, WORD_OR_INTEGER
	}

	private static final class OptSpec {
		final String name;
		final Arg arg;
		final boolean required;
		final String hoistPic;

		OptSpec(String name, Arg arg, boolean required, String hoistPic) {
			this.name = name;
			this.arg = arg;
			this.required = required;
			this.hoistPic = hoistPic;
		}
	}

	private static final class CommandSpec {
		final List<String> prefix;
		final List<String> flagChoice;
		final String flagFallback;
		final List<OptSpec> options;

		CommandSpec(List<String> prefix, List<String> flagChoice, String flagFallback, OptSpec... options) {
			this.prefix = prefix;
			this.flagChoice = flagChoice;
			this.flagFallback = flagFallback;
			this.options = Arrays.asList(options);
		}
	}

	private static final String NAME8 = "X(8)";

	private static OptSpec opt(String name) {
		return new OptSpec(name, Arg.WORD_OR_LITERAL, false, null);
	}

	private static OptSpec opt(String name, Arg arg) {
		return new OptSpec(name, arg, false, null);
	}

	private static OptSpec hoisted(String name, Arg arg, boolean required, String pic) {
		return new OptSpec(name, arg, required, pic);
	}

	private static OptSpec flag(String name) {
		return new OptSpec(name, Arg.NONE, false, null);
	}

	private static List<String> words(String... w) {
		return Arrays.asList(w);
	}

	/** Option order mirrors the grammar exactly; anything not listed is dropped. */
	private static final Map<String, CommandSpec> COMMANDS = new HashMap<String, CommandSpec>();
	static {
		COMMANDS.put("SEND_MAP", new CommandSpec(words("SEND"), null, null,
				hoisted("MAP", Arg.WORD_OR_LITERAL, true, NAME8), hoisted("MAPSET", Arg.WORD_OR_LITERAL, true, NAME8),
				opt("FROM"), opt("LENGTH"), flag("DATAONLY"), flag("MAPONLY"), flag("CURSOR"), flag("FORMFEED"),
				flag("ERASE"), flag("ERASEAUP"), flag("PRINT"), flag("FREEKB"), flag("ALARM"), flag("FRSET")));
		COMMANDS.put("SEND_TEXT", new CommandSpec(words("SEND", "TEXT"), null, null, opt("FROM"), opt("LENGTH"),
				flag("CURSOR"), flag("FORMFEED"), flag("ERASE"), flag("PRINT"), flag("FREEKB"), flag("ALARM"),
				flag("NLEOM")));
		COMMANDS.put("SEND_CONTROL", new CommandSpec(words("SEND", "CONTROL"), null, null, opt("CURSOR"),
				flag("ERASE"), flag("ERASEAUP"), flag("PRINT"), flag("FREEKB"), flag("ALARM"), flag("FRSET")));
		COMMANDS.put("RECEIVE_MAP", new CommandSpec(words("RECEIVE"), null, null,
				hoisted("MAP", Arg.WORD_OR_LITERAL, true, NAME8), opt("MAPSET"), opt("INTO"), opt("SET"),
				flag("TERMINAL")));
		COMMANDS.put("READQ", new CommandSpec(words("READQ"), words("TS", "TD"), "TS",
				hoisted("QUEUE", Arg.WORD, false, "X(16)"), opt("INTO", Arg.WORD), opt("LENGTH", Arg.WORD),
				opt("NUMITEMS", Arg.WORD), opt("SYSID", Arg.WORD)));
		COMMANDS.put("WRITEQ", new CommandSpec(words("WRITEQ"), words("TD", "TS"), "TS",
				hoisted("QUEUE", Arg.WORD, false, "X(16)"), opt("FROM", Arg.WORD),
				opt("LENGTH", Arg.WORD_OR_INTEGER), opt("SYSID", Arg.WORD)));
		COMMANDS.put("DELETEQ", new CommandSpec(words("DELETEQ"), words("TS", "TD"), "TS",
				hoisted("QUEUE", Arg.WORD, false, "X(16)"), opt("SYSID", Arg.WORD)));
		COMMANDS.put("RETURN", new CommandSpec(words("RETURN"), null, null,
				hoisted("TRANSID", Arg.WORD_OR_LITERAL, false, "X(4)"), opt("COMMAREA"), flag("IMMEDIATE"),
				opt("LENGTH")));
		COMMANDS.put("XCTL", new CommandSpec(words("XCTL"), null, null,
				hoisted("PROGRAM", Arg.WORD_OR_LITERAL, true, NAME8), opt("COMMAREA")));
		COMMANDS.put("LINK", new CommandSpec(words("LINK"), null, null,
				hoisted("PROGRAM", Arg.WORD_OR_LITERAL, true, NAME8), opt("COMMAREA", Arg.WORD), opt("LENGTH"),
				opt("DATALENGTH"), opt("SYSID"), flag("SYNCONRETURN"), opt("TRANSID")));
		COMMANDS.put("READ", new CommandSpec(words("READ"), null, null,
				hoisted("FILE", Arg.WORD_OR_LITERAL, true, NAME8), flag("UNCOMMITTED"), flag("UPDATE"), opt("INTO"),
				opt("SET"), opt("KEYLENGTH"), opt("SYSID"), opt("LENGTH"), flag("RBA"), flag("RRN"), flag("EQUAL"),
				flag("GTEQ"), flag("NOSUSPEND")));
		COMMANDS.put("READPREV", new CommandSpec(words("READPREV"), null, null,
				hoisted("FILE", Arg.WORD_OR_LITERAL, true, NAME8), opt("INTO"), opt("SET"), opt("RIDFLD"),
				flag("UPDATE"), opt("KEYLENGTH"), opt("REQID"), opt("SYSID"), opt("LENGTH"), flag("NOSUSPEND")));
		COMMANDS.put("DELETE", new CommandSpec(words("DELETE"), null, null,
				hoisted("FILE", Arg.WORD_OR_LITERAL, true, NAME8), opt("RIDFLD"), opt("KEYLENGTH"), opt("NUMREC"),
				opt("SYSID"), flag("NOSUSPEND")));
		COMMANDS.put("ENDBR", new CommandSpec(words("ENDBR"), null, null,
				hoisted("FILE", Arg.WORD_OR_LITERAL, true, NAME8), opt("REQID"), opt("SYSID")));
		COMMANDS.put("START", new CommandSpec(words("START"), null, null,
				hoisted("TRANSID", Arg.WORD_OR_LITERAL, true, "X(4)"), opt("INTERVAL"), opt("FROM"), opt("LENGTH")));
		COMMANDS.put("HANDLE_AID", new CommandSpec(words("HANDLE", "AID"), null, null, opt("PA1"), opt("PA2"),
				opt("PF1"), opt("ENTER"), opt("CLEAR"), opt("ANYKEY")));
		COMMANDS.put("HANDLE_CONDITION", new CommandSpec(words("HANDLE", "CONDITION"), null, null, opt("QIDERR")));
		COMMANDS.put("HANDLE_ABEND", new CommandSpec(words("HANDLE", "ABEND"), null, null, opt("LABEL"), opt("PROGRAM"),
				flag("CANCEL"), flag("RESET")));
	}

	/** Option spellings CICS accepts that the grammar only knows under another name. */
	private static final Map<String, String> OPTION_ALIASES = new HashMap<String, String>();
	static {
		OPTION_ALIASES.put("DATASET", "FILE");
		OPTION_ALIASES.put("QNAME", "QUEUE");
	}

	/** EIBRESP values for DFHRESP(...), from the CICS Application Programming Reference. */
	static final Map<String, Integer> DFHRESP_CODES = new HashMap<String, Integer>();
	static {
		Object[][] codes = { { "NORMAL", 0 }, { "ERROR", 1 }, { "RDATT", 2 }, { "WRBRK", 3 }, { "EOF", 4 },
				{ "EODS", 5 }, { "EOC", 6 }, { "INBFMH", 7 }, { "ENDINPT", 8 }, { "NONVAL", 9 }, { "NOSTART", 10 },
				{ "TERMIDERR", 11 }, { "FILENOTFOUND", 12 }, { "DSIDERR", 12 }, { "NOTFND", 13 }, { "DUPREC", 14 },
				{ "DUPKEY", 15 }, { "INVREQ", 16 }, { "IOERR", 17 }, { "NOSPACE", 18 }, { "NOTOPEN", 19 },
				{ "ENDFILE", 20 }, { "ILLOGIC", 21 }, { "LENGERR", 22 }, { "QZERO", 23 }, { "SIGNAL", 24 },
				{ "QBUSY", 25 }, { "ITEMERR", 26 }, { "PGMIDERR", 27 }, { "TRANSIDERR", 28 }, { "ENDDATA", 29 },
				{ "INVTSREQ", 30 }, { "EXPIRED", 31 }, { "RETPAGE", 32 }, { "RTEFAIL", 33 }, { "RTESOME", 34 },
				{ "TSIOERR", 35 }, { "MAPFAIL", 36 }, { "INVERRTERM", 37 }, { "INVMPSZ", 38 }, { "IGREQID", 39 },
				{ "OVERFLOW", 40 }, { "INVLDC", 41 }, { "NOSTG", 42 }, { "JIDERR", 43 }, { "QIDERR", 44 },
				{ "NOJBUFSP", 45 }, { "DSSTAT", 46 }, { "SELNERR", 47 }, { "FUNCERR", 48 }, { "UNEXPIN", 49 },
				{ "NOPASSBKRD", 50 }, { "NOPASSBKWR", 51 }, { "SYSIDERR", 53 }, { "ISCINVREQ", 54 },
				{ "ENQBUSY", 55 }, { "ENVDEFERR", 56 }, { "IGREQCD", 57 }, { "SESSIONERR", 58 }, { "SYSBUSY", 59 },
				{ "SESSBUSY", 60 }, { "NOTALLOC", 61 }, { "CBIDERR", 62 }, { "INVEXITREQ", 63 },
				{ "INVPARTNSET", 64 }, { "INVPARTN", 65 }, { "PARTNFAIL", 66 }, { "USERIDERR", 69 },
				{ "NOTAUTH", 70 }, { "VOLIDERR", 71 }, { "SUPPRESSED", 72 }, { "RESIDERR", 75 }, { "NOSPOOL", 80 },
				{ "TERMERR", 81 }, { "ROLLEDBACK", 82 }, { "END", 83 }, { "DISABLED", 84 }, { "ALLOCERR", 85 },
				{ "STRELERR", 86 }, { "OPENERR", 87 }, { "SPOLBUSY", 88 }, { "SPOLERR", 89 }, { "NODEIDERR", 90 },
				{ "TASKIDERR", 91 }, { "TCIDERR", 92 }, { "DSNNOTFOUND", 93 }, { "LOADING", 94 },
				{ "MODELIDERR", 95 }, { "OUTDESCRERR", 96 }, { "PARTNERIDERR", 97 }, { "PROFILEIDERR", 98 },
				{ "NETNAMEIDERR", 99 }, { "LOCKED", 100 }, { "RECORDBUSY", 101 }, { "UOWNOTFOUND", 102 },
				{ "UOWLNOTFOUND", 103 }, { "LINKABEND", 104 }, { "CHANGED", 105 }, { "PROCESSBUSY", 106 },
				{ "ACTIVITYBUSY", 107 }, { "PROCESSERR", 108 }, { "ACTIVITYERR", 109 }, { "CONTAINERERR", 110 },
				{ "EVENTERR", 111 }, { "TOKENERR", 112 }, { "NOTFINISHED", 113 }, { "POOLERR", 114 },
				{ "TIMERERR", 115 }, { "SYMBOLERR", 116 }, { "TEMPLATERR", 117 }, { "NOTSUPERUSER", 118 },
				{ "CSDERR", 119 }, { "DUPRES", 120 }, { "RESUNAVAIL", 121 }, { "CHANNELERR", 122 },
				{ "CCSIDERR", 123 }, { "TIMEDOUT", 124 }, { "CODEPAGEERR", 125 }, { "INCOMPLETE", 126 },
				{ "APPNOTFOUND", 127 }, { "BUSY", 128 } };
		for (Object[] c : codes)
			DFHRESP_CODES.put((String) c[0], (Integer) c[1]);
	}

	private static final int CODE_START = 7;
	private static final int CODE_END = 72;
	private static final Pattern WORD = Pattern.compile("^[A-Za-z0-9][A-Za-z0-9-]*$");
	private static final Pattern LITERAL = Pattern.compile("^(?:'[^']*'|\"[^\"]*\"|[+-]?\\d+(?:\\.\\d+)?)$");
	private static final Set<String> PASS_THROUGH = new HashSet<String>(Arrays.asList("LOAD", "ADDRESS", "IGNORE"));

	private CicsNormalizer() {
	}

	private static final class Option {
		String name;
		String arg;

		Option(String name, String arg) {
			this.name = name;
			this.arg = arg;
		}
	}

	private static final class Hoist {
		final String temp;
		final String pic;
		final String expr;

		Hoist(String temp, String pic, String expr) {
			this.temp = temp;
			this.pic = pic;
			this.expr = expr;
		}
	}

	private static final class Rewrite {
		String statement;
		final List<Hoist> hoists = new ArrayList<Hoist>();
		final List<String[]> notes = new ArrayList<String[]>();
		boolean replaced;
	}

	private static boolean isComment(String line) {
		return line.length() > 6 && (line.charAt(6) == '*' || line.charAt(6) == '/');
	}

	private static String slice(String s, int from, int to) {
		if (from >= s.length())
			return "";
		return s.substring(from, Math.min(to, s.length()));
	}

	private static String codeArea(String line) {
		return isComment(line) ? "" : slice(line, CODE_START, CODE_END);
	}

	private static String spaces(int n) {
		StringBuilder b = new StringBuilder();
		for (int i = 0; i < n; i++)
			b.append(' ');
		return b.toString();
	}

	private static String padEnd(String s, int n) {
		return s.length() >= n ? s : s + spaces(n - s.length());
	}

	/** Splits an EXEC CICS body into NAME / NAME(arg) options, keeping literals and nesting intact. */
	private static List<Option> parseOptions(String body) {
		List<Option> result = new ArrayList<Option>();
		Pattern name = Pattern.compile("^[A-Za-z0-9][A-Za-z0-9-]*");
		int i = 0;
		while (i < body.length()) {
			while (i < body.length() && Character.isWhitespace(body.charAt(i)))
				i++;
			if (i >= body.length())
				break;
			Matcher m = name.matcher(body.substring(i));
			if (!m.find()) {
				i++;
				continue;
			}
			String optName = m.group().toUpperCase(Locale.ROOT);
			i += m.group().length();
			int j = i;
			while (j < body.length() && Character.isWhitespace(body.charAt(j)))
				j++;
			if (j >= body.length() || body.charAt(j) != '(') {
				result.add(new Option(optName, null));
				continue;
			}
			int depth = 0;
			char quote = 0;
			int k = j;
			for (; k < body.length(); k++) {
				char ch = body.charAt(k);
				if (quote != 0) {
					if (ch == quote)
						quote = 0;
				} else if (ch == '\'' || ch == '"')
					quote = ch;
				else if (ch == '(')
					depth++;
				else if (ch == ')' && --depth == 0)
					break;
			}
			result.add(new Option(optName, body.substring(j + 1, Math.min(k, body.length())).replaceAll("\\s+", " ").trim()));
			i = k + 1;
		}
		return result;
	}

	private static String pickCommand(List<Option> options) {
		Set<String> names = new HashSet<String>();
		for (Option o : options)
			names.add(o.name);
		String first = options.isEmpty() ? null : options.get(0).name;
		if (first == null)
			return null;
		switch (first) {
		case "SEND":
			if (names.contains("MAP"))
				return "SEND_MAP";
			if (names.contains("CONTROL"))
				return "SEND_CONTROL";
			// A bare SEND (terminal write) is closest to SEND TEXT, which the grammar supports.
			return "SEND_TEXT";
		case "RECEIVE":
			return names.contains("MAP") ? "RECEIVE_MAP" : null;
		case "READ":
		case "READPREV":
		case "DELETE":
		case "ENDBR":
			return names.contains("FILE") || names.contains("DATASET") ? first : null;
		case "HANDLE":
			if (names.contains("AID"))
				return "HANDLE_AID";
			if (names.contains("CONDITION"))
				return "HANDLE_CONDITION";
			if (names.contains("ABEND"))
				return "HANDLE_ABEND";
			return null;
		case "READQ":
		case "WRITEQ":
		case "DELETEQ":
		case "RETURN":
		case "XCTL":
		case "LINK":
			return first;
		case "START":
			return names.contains("TRANSID") ? "START" : null;
		default:
			return null;
		}
	}

	private static boolean argAccepted(String arg, Arg kind) {
		if (kind == Arg.NONE)
			return false;
		if (WORD.matcher(arg).matches())
			return true;
		if (kind == Arg.WORD_OR_LITERAL)
			return LITERAL.matcher(arg).matches();
		if (kind == Arg.WORD_OR_INTEGER)
			return arg.matches("^\\d+$");
		return false;
	}

	private static Rewrite rewriteCommand(String body) {
		List<Option> parsed = parseOptions(body);
		for (Option o : parsed)
			if (OPTION_ALIASES.containsKey(o.name))
				o.name = OPTION_ALIASES.get(o.name);
		if (parsed.isEmpty() || PASS_THROUGH.contains(parsed.get(0).name))
			return null;

		String commandId = pickCommand(parsed);
		String describe = parsed.get(0).name + (parsed.size() > 1 ? " " + parsed.get(1).name : "");
		Rewrite r = new Rewrite();
		if (commandId == null) {
			r.statement = "CONTINUE";
			r.replaced = true;
			r.notes.add(new String[] { "REPLACED_WITH_CONTINUE",
					"EXEC CICS " + describe + " is not supported by the parser; replaced with CONTINUE" });
			return r;
		}

		CommandSpec spec = COMMANDS.get(commandId);
		Set<String> consumed = new HashSet<String>(spec.prefix);
		List<String> out = new ArrayList<String>(spec.prefix);
		if (spec.flagChoice != null) {
			String present = null;
			for (String n : spec.flagChoice)
				for (Option o : parsed)
					if (present == null && o.name.equals(n))
						present = n;
			out.add(present != null ? present : spec.flagFallback);
			consumed.addAll(spec.flagChoice);
		}

		Map<String, Option> byName = new LinkedHashMap<String, Option>();
		for (Option o : parsed)
			byName.put(o.name, o);
		// CICS defaults RECEIVE MAP's INTO to the map name + 'I'; the grammar needs it explicit.
		if (commandId.equals("RECEIVE_MAP") && !byName.containsKey("INTO") && !byName.containsKey("SET")) {
			Option map = byName.get("MAP");
			String mapName = map == null || map.arg == null ? null : map.arg.replaceAll("^['\"]|['\"]$", "");
			if (mapName != null && WORD.matcher(mapName).matches()) {
				byName.put("INTO", new Option("INTO", mapName + "I"));
				r.notes.add(new String[] { "DEFAULT_MADE_EXPLICIT", "implicit INTO(" + mapName + "I) made explicit" });
			}
		}
		for (OptSpec os : spec.options) {
			Option value = byName.get(os.name);
			// CICS defaults MAPSET to the map name; the grammar requires it spelled out.
			if (value == null && os.name.equals("MAPSET") && os.required) {
				Option map = byName.get("MAP");
				if (map != null && map.arg != null)
					value = new Option("MAPSET", map.arg);
			}
			if (value == null) {
				if (os.required) {
					r.notes.add(new String[] { "REPLACED_WITH_CONTINUE",
							"EXEC CICS " + describe + " is missing required " + os.name + "; replaced with CONTINUE" });
					r.statement = "CONTINUE";
					r.replaced = true;
					r.hoists.clear();
					return r;
				}
				continue;
			}
			consumed.add(os.name);
			if (os.arg == Arg.NONE) {
				if (value.arg != null)
					r.notes.add(new String[] { "DROPPED_OPTION",
							os.name + "(" + value.arg + ") reduced to " + os.name + "; argument not supported" });
				out.add(os.name);
				continue;
			}
			if (value.arg == null) {
				r.notes.add(new String[] { "DROPPED_OPTION", os.name + " without an argument dropped" });
				continue;
			}
			if (argAccepted(value.arg, os.arg)) {
				out.add(os.name + "(" + value.arg + ")");
				continue;
			}
			if (os.hoistPic != null) {
				String temp = "ALSM-CICS-" + os.name;
				r.hoists.add(new Hoist(temp, os.hoistPic, value.arg));
				out.add(os.name + "(" + temp + ")");
				r.notes.add(new String[] { "HOISTED_ARGUMENT", os.name + "(" + value.arg + ") moved into " + temp });
				continue;
			}
			if (os.required) {
				r.notes.add(new String[] { "REPLACED_WITH_CONTINUE", "EXEC CICS " + describe + ": " + os.name + "("
						+ value.arg + ") cannot be expressed; replaced with CONTINUE" });
				r.statement = "CONTINUE";
				r.replaced = true;
				r.hoists.clear();
				return r;
			}
			r.notes.add(new String[] { "DROPPED_OPTION",
					os.name + "(" + value.arg + ") dropped; only a single name or literal is accepted" });
		}
		for (Option o : parsed)
			if (!consumed.contains(o.name))
				r.notes.add(new String[] { "DROPPED_OPTION", o.name + (o.arg != null ? "(" + o.arg + ")" : "")
						+ " dropped; not supported for " + String.join(" ", spec.prefix) });

		StringBuilder statement = new StringBuilder("EXEC CICS");
		for (String t : out)
			statement.append(' ').append(t);
		r.statement = statement.toString();
		return r;
	}

	/** Splits text on whitespace without breaking quoted literals. */
	private static List<String> splitPreservingLiterals(String text) {
		List<String> pieces = new ArrayList<String>();
		StringBuilder current = new StringBuilder();
		char quote = 0;
		for (char ch : text.toCharArray()) {
			if (quote != 0) {
				current.append(ch);
				if (ch == quote)
					quote = 0;
			} else if (ch == '\'' || ch == '"') {
				quote = ch;
				current.append(ch);
			} else if (Character.isWhitespace(ch)) {
				if (current.length() > 0)
					pieces.add(current.toString());
				current.setLength(0);
			} else
				current.append(ch);
		}
		if (current.length() > 0)
			pieces.add(current.toString());
		return pieces;
	}

	/** Lays code out in area B (cols 8-72), continuing on extra lines as needed. */
	private static List<String> layout(String text, int indent, int firstLineSlack) {
		List<String> lines = new ArrayList<String>();
		int fullWidth = CODE_END - CODE_START;
		int width = fullWidth - firstLineSlack;
		int firstIndent = Math.max(indent, 4);
		String current = spaces(firstIndent);
		for (String piece : splitPreservingLiterals(text)) {
			String candidate = current.trim().isEmpty() ? current + piece : current + " " + piece;
			if (candidate.length() > width && !current.trim().isEmpty()) {
				lines.add(current);
				width = fullWidth;
				current = spaces(firstIndent + 4) + piece;
			} else
				current = candidate;
		}
		if (!current.trim().isEmpty())
			lines.add(current);
		List<String> result = new ArrayList<String>();
		for (String l : lines)
			result.add(spaces(CODE_START) + l);
		return result;
	}

	private static String commentOut(String line) {
		String padded = padEnd(line, 7);
		return padded.substring(0, 6) + "*" + padded.substring(7);
	}

	private static final Pattern DFHRESP = Pattern.compile("(?i)DFHRESP\\s*\\(\\s*([A-Z0-9]+)\\s*\\)");

	private static String inlineDfhresp(String line, int lineNo, List<Change> changes) {
		if (isComment(line))
			return line;
		String area = slice(line, CODE_START, CODE_END);
		Matcher m = DFHRESP.matcher(area);
		StringBuffer replaced = new StringBuffer();
		boolean any = false;
		while (m.find()) {
			Integer code = DFHRESP_CODES.get(m.group(1).toUpperCase(Locale.ROOT));
			if (code == null) {
				m.appendReplacement(replaced, Matcher.quoteReplacement(m.group()));
				continue;
			}
			any = true;
			changes.add(new Change("DFHRESP_INLINED", lineNo, "DFHRESP(" + m.group(1).toUpperCase(Locale.ROOT) + ") -> " + code));
			m.appendReplacement(replaced, Matcher.quoteReplacement(padEnd(String.valueOf(code), m.group().length())));
		}
		if (!any)
			return line;
		m.appendTail(replaced);
		return line.substring(0, Math.min(CODE_START, line.length())) + replaced + slice(line, CODE_END, Integer.MAX_VALUE);
	}

	/** The parser rejects an INPUT-OUTPUT SECTION header with no FILE-CONTROL beneath it. */
	private static void removeEmptyInputOutputSection(List<String> lines, List<Change> changes) {
		for (int i = 0; i < lines.size(); i++) {
			if (!codeArea(lines.get(i)).matches("(?i)^\\s*INPUT-OUTPUT\\s+SECTION\\s*\\.\\s*$"))
				continue;
			int j = i + 1;
			while (j < lines.size() && codeArea(lines.get(j)).trim().isEmpty())
				j++;
			if (j < lines.size() && codeArea(lines.get(j)).matches("(?i)^\\s*DATA\\s+DIVISION\\b.*")) {
				lines.set(i, commentOut(lines.get(i)));
				changes.add(new Change("EMPTY_SECTION_REMOVED", i + 1, "empty INPUT-OUTPUT SECTION commented out"));
			}
		}
	}

	private static final Pattern PARAGRAPH_HEADER = Pattern.compile("(?i)^ {0,3}([A-Z0-9][A-Z0-9-]*)\\s*\\.\\s*$");
	private static final Pattern SECTION_HEADER = Pattern.compile("(?i)^ {0,3}[A-Z0-9][A-Z0-9-]*\\s+SECTION\\s*\\..*$");

	/**
	 * A paragraph name defined twice in one section (the CardDemo programs do it with an empty
	 * EXIT paragraph) makes the translator stop with "Duplicate Paragraph". The later definition
	 * is renamed: execution still falls through it in the same order, and a PERFORM of the name
	 * keeps reaching the first one, as it does in the compiler that accepted the program.
	 */
	private static void renameDuplicateParagraphs(List<String> lines, List<Change> changes) {
		boolean inProcedure = false;
		java.util.Map<String, Integer> seen = new java.util.HashMap<String, Integer>();
		for (int i = 0; i < lines.size(); i++) {
			String area = codeArea(lines.get(i));
			if (!inProcedure) {
				inProcedure = area.matches("(?i)^\\s*PROCEDURE\\s+DIVISION\\b.*");
				continue;
			}
			if (SECTION_HEADER.matcher(area).matches()) {
				seen.clear();
				continue;
			}
			Matcher header = PARAGRAPH_HEADER.matcher(area);
			if (!header.matches())
				continue;
			String name = header.group(1).toUpperCase(Locale.ROOT);
			Integer count = seen.get(name);
			if (count == null) {
				seen.put(name, 1);
				continue;
			}
			seen.put(name, count + 1);
			String renamed = header.group(1) + "-D" + count;
			String line = lines.get(i);
			lines.set(i, line.substring(0, Math.min(CODE_START, line.length())) + area.replace(header.group(1), renamed)
					+ slice(line, CODE_END, Integer.MAX_VALUE));
			changes.add(new Change("DUPLICATE_PARAGRAPH_RENAMED", i + 1, header.group(1) + " defined again, renamed " + renamed));
		}
	}

	private static final Set<String> STATEMENT_VERBS = new HashSet<String>(Arrays.asList("MOVE", "PERFORM", "DISPLAY", "GO",
			"IF", "SET", "CALL", "ADD", "SUBTRACT", "MULTIPLY", "DIVIDE", "COMPUTE", "INITIALIZE", "EXEC", "STRING",
			"UNSTRING", "INSPECT", "READ", "WRITE", "REWRITE", "OPEN", "CLOSE", "STOP", "EXIT", "CONTINUE", "NEXT",
			"EVALUATE", "ACCEPT", "CANCEL", "GOBACK", "DELETE", "START", "RETURN", "SORT", "MERGE", "SEARCH"));
	private static final Set<String> OPEN_OPERATOR = new HashSet<String>(Arrays.asList("AND", "OR", "NOT", "EQUAL", "TO",
			"THAN", "IS", "GREATER", "LESS", "=", ">", "<", ">=", "<=", "NOT=", "<>"));

	/** True when the text has an AND / OR outside parentheses and quotes. */
	private static boolean hasTopLevelLogical(String text) {
		int depth = 0;
		char quote = 0;
		for (int i = 0; i < text.length(); i++) {
			char ch = text.charAt(i);
			if (quote != 0) {
				if (ch == quote)
					quote = 0;
			} else if (ch == '\'' || ch == '"')
				quote = ch;
			else if (ch == '(')
				depth++;
			else if (ch == ')')
				depth--;
			else if (depth == 0 && Character.isLetter(ch) && (i == 0 || !isNameChar(text.charAt(i - 1)))) {
				int end = i;
				while (end < text.length() && isNameChar(text.charAt(end)))
					end++;
				String word = text.substring(i, end).toUpperCase(Locale.ROOT);
				if (word.equals("AND") || word.equals("OR"))
					return true;
				i = end - 1;
			}
		}
		return false;
	}

	private static boolean isNameChar(char ch) {
		return Character.isLetterOrDigit(ch) || ch == '-' || ch == '_';
	}

	private static int parenDepth(String text) {
		int depth = 0;
		char quote = 0;
		for (int i = 0; i < text.length(); i++) {
			char ch = text.charAt(i);
			if (quote != 0) {
				if (ch == quote)
					quote = 0;
			} else if (ch == '\'' || ch == '"')
				quote = ch;
			else if (ch == '(')
				depth++;
			else if (ch == ')')
				depth--;
		}
		return depth;
	}

	private static boolean mentionsVerb(String text) {
		for (String word : text.toUpperCase(Locale.ROOT).replaceAll("'[^']*'|\"[^\"]*\"", " ").split("[^A-Z0-9-]+"))
			if (STATEMENT_VERBS.contains(word))
				return true;
		return false;
	}

	private static boolean endsWithOperator(String text) {
		String[] words = text.trim().toUpperCase(Locale.ROOT).split("\\s+");
		return words.length > 0 && OPEN_OPERATOR.contains(words[words.length - 1]);
	}

	/** Puts a rewritten code area back between the untouched sequence columns and the identification area. */
	private static String withArea(String line, String area) {
		String tail = slice(line, CODE_END, Integer.MAX_VALUE);
		if (!tail.isEmpty())
			area = padEnd(area, CODE_END - CODE_START);
		return line.substring(0, Math.min(CODE_START, line.length())) + area + tail;
	}

	private static final Pattern PARENTHESIZED_COMPARISON = Pattern.compile(
			"(?i)\\b(IF|UNTIL|WHEN|AND|OR)(\\s+)([A-Z0-9][A-Z0-9-]*)\\s+((?:IS\\s+)?(?:NOT\\s*)?(?:=|EQUAL(?:\\s+TO)?))\\s*\\(");
	private static final Set<String> FIGURATIVE = new HashSet<String>(Arrays.asList("ZERO", "ZEROS", "ZEROES", "SPACE",
			"SPACES", "HIGH-VALUE", "HIGH-VALUES", "LOW-VALUE", "LOW-VALUES", "QUOTE", "QUOTES"));

	/** Splits on blanks outside quotes. */
	private static List<String> blankSeparated(String text) {
		List<String> tokens = new ArrayList<String>();
		StringBuilder token = new StringBuilder();
		char quote = 0;
		for (int i = 0; i < text.length(); i++) {
			char ch = text.charAt(i);
			if (quote != 0) {
				token.append(ch);
				if (ch == quote)
					quote = 0;
			} else if (ch == '\'' || ch == '"') {
				quote = ch;
				token.append(ch);
			} else if (Character.isWhitespace(ch)) {
				if (token.length() > 0) {
					tokens.add(token.toString());
					token.setLength(0);
				}
			} else
				token.append(ch);
		}
		if (token.length() > 0)
			tokens.add(token.toString());
		return tokens;
	}

	/** Lays words out in code areas of at most width characters; null when a word alone is too long. */
	private static List<String> wrapWords(List<String> words, int indent, int width) {
		List<String> out = new ArrayList<String>();
		StringBuilder line = new StringBuilder(spaces(indent));
		boolean empty = true;
		for (String word : words) {
			if (spaces(indent).length() + word.length() > width)
				return null;
			if (!empty && line.length() + 1 + word.length() > width) {
				out.add(line.toString());
				line = new StringBuilder(spaces(indent + 3));
				empty = true;
			}
			if (!empty)
				line.append(' ');
			line.append(word);
			empty = false;
		}
		out.add(line.toString());
		return out;
	}

	/**
	 * IF subject = ( a OR b ) and IF ZERO = ( a AND b AND c ): an abbreviated comparison whose
	 * objects are in parentheses, which the grammar does not take. It is written out as
	 * (subject = a OR subject = b); a figurative subject (ZERO, SPACE ...) goes on the right,
	 * where the grammar takes it. Only an equality with plain single-word objects is rewritten,
	 * anything else (subscripts, arithmetic, NOT inside) is left as it is. The statement keeps
	 * its number of lines when it fits, so later line numbers stay those of the source.
	 */
	private static void expandParenthesizedComparisons(List<String> lines, List<Change> changes) {
		boolean inProcedure = false;
		for (int i = 0; i < lines.size(); i++) {
			String area = codeArea(lines.get(i));
			if (!inProcedure) {
				inProcedure = area.toUpperCase(Locale.ROOT).matches("^\\s*PROCEDURE\\s+DIVISION\\b.*");
				continue;
			}
			Matcher m = PARENTHESIZED_COMPARISON.matcher(area);
			if (!m.find())
				continue;
			// From the opening parenthesis to its closing one, over as many lines as it takes.
			StringBuilder inner = new StringBuilder();
			int depth = 1;
			int last = -1;
			int close = -1;
			char quote = 0;
			boolean comment = false;
			for (int j = i; j < lines.size() && j <= i + 20 && close < 0; j++) {
				comment |= isComment(lines.get(j));
				String a = codeArea(lines.get(j));
				for (int k = j == i ? m.end() : 0; k < a.length(); k++) {
					char ch = a.charAt(k);
					if (quote != 0) {
						if (ch == quote)
							quote = 0;
					} else if (ch == '\'' || ch == '"')
						quote = ch;
					else if (ch == '(')
						depth++;
					else if (ch == ')' && --depth == 0) {
						last = j;
						close = k;
						break;
					}
					inner.append(ch);
				}
				inner.append(' ');
			}
			if (close < 0 || comment)
				continue;
			List<String> tokens = blankSeparated(inner.toString());
			boolean plain = tokens.size() >= 3 && tokens.size() % 2 == 1;
			for (int t = 0; plain && t < tokens.size(); t++) {
				String word = tokens.get(t).toUpperCase(Locale.ROOT);
				boolean joiner = word.equals("AND") || word.equals("OR");
				plain = (t % 2 == 1) == joiner && (joiner || (!OPEN_OPERATOR.contains(word) && word.indexOf('(') < 0
						&& word.indexOf(')') < 0));
			}
			if (!plain)
				continue;
			String subject = m.group(3);
			String operator = m.group(4).trim().replaceAll("\\s+", " ");
			boolean figurative = FIGURATIVE.contains(subject.toUpperCase(Locale.ROOT));
			StringBuilder condition = new StringBuilder("(");
			for (int t = 0; t < tokens.size(); t += 2) {
				if (t > 0)
					condition.append(' ').append(tokens.get(t - 1)).append(' ');
				condition.append(figurative ? tokens.get(t) + " " + operator + " " + subject
						: subject + " " + operator + " " + tokens.get(t));
			}
			condition.append(')');
			String lastArea = codeArea(lines.get(last));
			String text = area.substring(0, m.start(3)) + condition + lastArea.substring(close + 1);
			int indent = area.length() - area.replaceAll("^\\s+", "").length();
			List<String> wrapped = wrapWords(blankSeparated(text), indent, CODE_END - CODE_START);
			if (wrapped == null)
				continue;
			String head = lines.get(i).substring(0, Math.min(CODE_START, lines.get(i).length()));
			List<String> replacement = new ArrayList<String>();
			for (int w = 0; w < wrapped.size(); w++)
				replacement.add((w == 0 ? head : spaces(CODE_START)) + wrapped.get(w));
			while (replacement.size() < last - i + 1)
				replacement.add("");
			for (int l = last; l >= i; l--)
				lines.remove(l);
			lines.addAll(i, replacement);
			changes.add(new Change("PARENTHESIZED_COMPARISON_EXPANDED", i + 1,
					subject + " " + operator + " (...) written out as one comparison per object"));
			i += replacement.size() - 1;
		}
	}

	private static final Pattern ISOLATION_CLAUSE = Pattern.compile("(?i)\\bWITH\\s+(?:UR|CS|RS|RR)\\b");

	/**
	 * DB2 isolation clause (WITH UR, CS, RS, RR) of an EXEC SQL statement: the grammar of the
	 * statement does not know it. It is blanked out in place, so lines and columns stay as they
	 * were; the converted program reads with the isolation of the JDBC connection.
	 */
	private static void removeIsolationClauses(List<String> lines, List<Change> changes) {
		boolean inSql = false;
		for (int i = 0; i < lines.size(); i++) {
			String line = lines.get(i);
			String area = codeArea(line);
			String upper = area.toUpperCase(Locale.ROOT);
			if (!inSql && upper.matches(".*\\bEXEC\\s+SQL\\b.*"))
				inSql = true;
			if (inSql) {
				Matcher clause = ISOLATION_CLAUSE.matcher(area);
				StringBuffer blanked = new StringBuffer();
				boolean found = false;
				while (clause.find()) {
					found = true;
					clause.appendReplacement(blanked, Matcher.quoteReplacement(spaces(clause.end() - clause.start())));
				}
				if (found) {
					clause.appendTail(blanked);
					lines.set(i, line.substring(0, Math.min(CODE_START, line.length())) + blanked
							+ slice(line, CODE_END, Integer.MAX_VALUE));
					changes.add(new Change("SQL_ISOLATION_CLAUSE_REMOVED", i + 1, "WITH UR/CS/RS/RR removed from an EXEC SQL statement"));
				}
			}
			if (inSql && upper.matches(".*\\bEND-EXEC\\b.*"))
				inSql = false;
		}
	}

	private static final Pattern LEVEL_78 = Pattern.compile(
			"(?i)^(\\s*)78\\s+([A-Z0-9][A-Z0-9-]*)\\s+VALUE\\s+(?:IS\\s+)?('(?:[^']|'')*'|\"(?:[^\"]|\"\")*\"|[+-]?\\d+(?:\\.\\d+)?)\\s*\\.\\s*$");

	/**
	 * 78 NAME VALUE literal. is a constant of Micro Focus and others, not of the grammar: the
	 * translator takes the name for a group and writes a broken Model. It is written as an elementary
	 * item with the value (01 NAME PIC X(n) VALUE literal.), which a MOVE or a comparison reads the
	 * same way. The item can be changed by the program, which a constant cannot; the programs seen
	 * only read them. A 78 with an expression as its value is left as it is.
	 */
	private static void rewriteLevel78Constants(List<String> lines, List<Change> changes) {
		for (int i = 0; i < lines.size(); i++) {
			String line = lines.get(i);
			String area = codeArea(line);
			Matcher m = LEVEL_78.matcher(area);
			if (!m.matches())
				continue;
			String literal = m.group(3);
			String picture;
			if (literal.startsWith("'") || literal.startsWith("\"")) {
				char quote = literal.charAt(0);
				String body = literal.substring(1, literal.length() - 1).replace("" + quote + quote, "" + quote);
				picture = "X(" + Math.max(1, body.length()) + ")";
			} else {
				boolean signed = literal.startsWith("-") || literal.startsWith("+");
				String digits = signed ? literal.substring(1) : literal;
				int point = digits.indexOf('.');
				String whole = point < 0 ? digits : digits.substring(0, point);
				picture = (signed ? "S" : "") + "9(" + whole.length() + ")"
						+ (point < 0 ? "" : "V9(" + (digits.length() - point - 1) + ")");
			}
			String text = m.group(1) + "01 " + m.group(2) + " PIC " + picture + " VALUE " + literal + ".";
			int width = CODE_END - CODE_START;
			String prefix = line.substring(0, Math.min(CODE_START, line.length()));
			if (text.length() <= width) {
				lines.set(i, prefix + padEnd(text, width) + slice(line, CODE_END, Integer.MAX_VALUE));
			} else {
				List<String> wrapped = wrapWords(blankSeparated(text), m.group(1).length(), width);
				if (wrapped == null)
					continue;
				lines.set(i, prefix + wrapped.get(0));
				for (int k = 1; k < wrapped.size(); k++)
					lines.add(i + k, spaces(CODE_START) + wrapped.get(k));
				i += wrapped.size() - 1;
			}
			changes.add(new Change("LEVEL_78_CONSTANT_REWRITTEN", i + 1, "78 " + m.group(2) + " written as 01 " + m.group(2)));
		}
	}

	/**
	 * Marks a FUNCTION TRIM call that was rewritten to FUNCTION REVERSE: the first argument is this
	 * literal, which Cobol2Java drops while it writes trim() for reverse().
	 */
	public static final String TRIM_MARKER = "ALSM$TRIM";

	private static final Pattern TRIM_CALL = Pattern.compile("(?i)\\bFUNCTION\\s+TRIM\\s*\\(");

	private static boolean insideLiteral(String text, int position) {
		char quote = 0;
		for (int i = 0; i < position && i < text.length(); i++) {
			char ch = text.charAt(i);
			if (quote != 0) {
				if (ch == quote)
					quote = 0;
			} else if (ch == '\'' || ch == '"')
				quote = ch;
		}
		return quote != 0;
	}

	/** Index of the parenthesis closing the one opened at open, or -1 when the line ends first. */
	private static int closingParenthesis(String text, int open) {
		int depth = 0;
		char quote = 0;
		for (int i = open; i < text.length(); i++) {
			char ch = text.charAt(i);
			if (quote != 0) {
				if (ch == quote)
					quote = 0;
			} else if (ch == '\'' || ch == '"')
				quote = ch;
			else if (ch == '(')
				depth++;
			else if (ch == ')' && --depth == 0)
				return i;
		}
		return -1;
	}

	/**
	 * FUNCTION TRIM(x): the scanner of the translator has no TRIM among its function names and stops
	 * at it. The call is written as FUNCTION REVERSE(marker x), a function it knows, and Cobol2Java
	 * turns the marker back into trim(x). TRIM(x LEADING) and TRIM(x TRAILING) are left as they are.
	 * The longer text can push a line past column 72, so such a line is laid out again.
	 */
	private static void rewriteTrimFunction(List<String> lines, List<Change> changes) {
		for (int i = 0; i < lines.size(); i++) {
			String line = lines.get(i);
			String area = codeArea(line);
			if (!area.toUpperCase(Locale.ROOT).contains("TRIM"))
				continue;
			StringBuilder out = new StringBuilder();
			int position = 0;
			boolean found = false;
			Matcher call = TRIM_CALL.matcher(area);
			while (call.find()) {
				if (insideLiteral(area, call.start()))
					continue;
				int close = closingParenthesis(area, call.end() - 1);
				String inner = close < 0 ? area.substring(call.end()) : area.substring(call.end(), close);
				if (inner.trim().toUpperCase(Locale.ROOT).matches("(?s).*\\b(LEADING|TRAILING)$"))
					continue;
				out.append(area, position, call.start());
				out.append("FUNCTION REVERSE(\"").append(TRIM_MARKER).append("\" ");
				position = call.end();
				found = true;
			}
			if (!found)
				continue;
			out.append(area.substring(position));
			String rewritten = out.toString();
			String prefix = line.substring(0, Math.min(CODE_START, line.length()));
			int width = CODE_END - CODE_START;
			String trimmedRight = rewritten.replaceAll("\\s+$", "");
			if (trimmedRight.length() <= width) {
				lines.set(i, prefix + padEnd(trimmedRight, width) + slice(line, CODE_END, Integer.MAX_VALUE));
			} else {
				int indent = 0;
				while (indent < rewritten.length() && rewritten.charAt(indent) == ' ')
					indent++;
				List<String> wrapped = wrapWords(blankSeparated(rewritten), indent, width);
				if (wrapped == null)
					continue; // a word alone is too long: leave the line, the scanner will say where
				lines.set(i, prefix + wrapped.get(0));
				for (int k = 1; k < wrapped.size(); k++)
					lines.add(i + k, spaces(CODE_START) + wrapped.get(k));
				i += wrapped.size() - 1;
			}
			changes.add(new Change("FUNCTION_TRIM_REWRITTEN", i + 1, "FUNCTION TRIM written as FUNCTION REVERSE with a marker"));
		}
	}

	private static final Pattern TOP_OF_FORM_NAME = Pattern.compile("(?i)\\bC01\\s+IS\\s+([A-Z][A-Z0-9-]*)");

	/**
	 * SPECIAL-NAMES: C01 IS name makes name the top-of-form channel, used as WRITE ... AFTER name.
	 * The translator reads name as a data item and stops at it ("Unknown Symbol"); channel 1 is
	 * the top of the page, which AFTER ADVANCING PAGE says. Other channels have no such form and
	 * are left alone.
	 */
	private static void rewriteChannelMnemonics(List<String> lines, List<Change> changes) {
		List<String> names = new ArrayList<String>();
		int procedure = -1;
		for (int i = 0; i < lines.size() && procedure < 0; i++) {
			String area = codeArea(lines.get(i));
			if (area.toUpperCase(Locale.ROOT).matches("^\\s*PROCEDURE\\s+DIVISION\\b.*")) {
				procedure = i;
				break;
			}
			Matcher name = TOP_OF_FORM_NAME.matcher(area);
			while (name.find())
				names.add(name.group(1).toUpperCase(Locale.ROOT));
		}
		if (names.isEmpty() || procedure < 0)
			return;
		for (int i = procedure + 1; i < lines.size(); i++) {
			String line = lines.get(i);
			String area = codeArea(line);
			String replaced = area;
			for (String name : names)
				replaced = Pattern.compile("(?i)(?<![A-Z0-9-])(AFTER|BEFORE)(\\s+ADVANCING)?\\s+" + Pattern.quote(name)
						+ "(?![A-Z0-9-])").matcher(replaced).replaceAll("$1 ADVANCING PAGE");
			if (replaced.equals(area))
				continue;
			replaced = replaced.replaceAll("\\s+$", "");
			if (replaced.length() > CODE_END - CODE_START)
				continue;
			lines.set(i, withArea(line, replaced));
			changes.add(new Change("CHANNEL_MNEMONIC_AS_PAGE", i + 1, "AFTER/BEFORE the C01 mnemonic written as ADVANCING PAGE"));
		}
	}

	/**
	 * EVALUATE TRUE ... WHEN cond-name AND other (a compound condition starting with a condition
	 * name) stops the parser at the AND, though it takes the same condition once it sits inside
	 * NOT ( ... ). The condition is wrapped as NOT (NOT (...)), which means the same.
	 */
	private static void wrapCompoundWhenConditions(List<String> lines, List<Change> changes) {
		boolean inProcedure = false;
		List<Boolean> openers = new ArrayList<Boolean>(); // true = EVALUATE TRUE, false = anything else (SEARCH ...)
		for (int i = 0; i < lines.size(); i++) {
			String area = codeArea(lines.get(i));
			String upper = area.toUpperCase(Locale.ROOT);
			if (!inProcedure) {
				inProcedure = upper.matches("^\\s*PROCEDURE\\s+DIVISION\\b.*");
				continue;
			}
			if (upper.matches(".*\\bEND-(EVALUATE|SEARCH)\\b.*") && !openers.isEmpty())
				openers.remove(openers.size() - 1);
			if (upper.matches(".*\\bEVALUATE\\b.*") && !upper.matches(".*\\bEND-EVALUATE\\b.*"))
				openers.add(upper.matches(".*\\bEVALUATE\\s+TRUE\\s*$") || upper.matches(".*\\bEVALUATE\\s+TRUE\\s*\\.$"));
			else if (upper.matches(".*\\bSEARCH\\b.*") && !upper.matches(".*\\bEND-SEARCH\\b.*"))
				openers.add(Boolean.FALSE);
			if (upper.trim().endsWith("."))
				openers.clear();

			Matcher when = Pattern.compile("(?i)^(\\s*WHEN\\s+)(.*)$").matcher(area);
			if (openers.isEmpty() || !openers.get(openers.size() - 1) || !when.matches())
				continue;
			String condition = when.group(2).replaceAll("\\s+$", "");
			if (condition.trim().isEmpty() || condition.trim().toUpperCase(Locale.ROOT).startsWith("OTHER")
					|| upper.matches(".*\\bALSO\\b.*"))
				continue;
			// Following lines that go on with the same condition.
			int last = i;
			StringBuilder joined = new StringBuilder(condition);
			for (int j = i + 1; j < lines.size(); j++) {
				String next = codeArea(lines.get(j));
				if (next.trim().isEmpty())
					continue;
				String nextUpper = next.trim().toUpperCase(Locale.ROOT);
				boolean continues = parenDepth(joined.toString()) > 0 || endsWithOperator(joined.toString())
						|| nextUpper.matches("^(AND|OR)\\b.*") || nextUpper.matches("^(AND|OR)\\(.*");
				if (!continues)
					break;
				joined.append(' ').append(next.trim());
				last = j;
			}
			String text = joined.toString();
			String unwrapped = text.trim();
			while (unwrapped.startsWith("(") && unwrapped.endsWith(")") && parenDepth(unwrapped.substring(1, unwrapped.length() - 1)) == 0) {
				unwrapped = unwrapped.substring(1, unwrapped.length() - 1).trim();
			}
			boolean hasSubscriptRefMod = Pattern.compile("\\([^)]+\\)\\s*\\([^):]+:[^)]*\\)").matcher(text).find();
			if ((!hasTopLevelLogical(unwrapped) && !hasSubscriptRefMod) || mentionsVerb(text) || parenDepth(text) != 0
					|| text.toUpperCase(Locale.ROOT).matches("^\\s*NOT\\s*\\(\\s*NOT\\s*\\(.*"))
				continue;
			String firstLine = when.group(1) + "NOT (NOT (" + condition;
			String lastArea = last == i ? firstLine : codeArea(lines.get(last));
			String closed = lastArea.replaceAll("\\s+$", "") + "))";
			if (firstLine.length() <= CODE_END - CODE_START && closed.length() <= CODE_END - CODE_START) {
				if (last == i) {
					lines.set(i, withArea(lines.get(i), closed));
				} else {
					lines.set(i, withArea(lines.get(i), firstLine));
					lines.set(last, withArea(lines.get(last), closed));
				}
				changes.add(new Change("WHEN_CONDITION_WRAPPED", i + 1, "compound WHEN condition wrapped as NOT (NOT (...))"));
				i = last;
			} else if (last == i) {
				List<String> wrapped = wrapWords(blankSeparated("WHEN NOT (NOT (" + condition + "))"),
						when.group(1).length() - when.group(1).trim().length(), CODE_END - CODE_START);
				if (wrapped.stream().allMatch((w) -> w.length() <= CODE_END - CODE_START)) {
					lines.set(i, withArea(lines.get(i), wrapped.get(0)));
					for (int k = 1; k < wrapped.size(); k++) {
						lines.add(i + k, withArea("       ", wrapped.get(k)));
					}
					changes.add(new Change("WHEN_CONDITION_WRAPPED", i + 1, "compound WHEN condition wrapped as NOT (NOT (...))"));
					i += wrapped.size() - 1;
				}
			}
		}
	}

	/** ',' / ';' as plain separators (STRING A, B ...) are legal COBOL the grammar rejects. */
	private static String removeSeparatorCommas(String line, int lineNo, List<Change> changes) {
		if (isComment(line))
			return line;
		String area = slice(line, CODE_START, CODE_END);
		StringBuilder out = new StringBuilder();
		char quote = 0;
		int count = 0;
		for (int i = 0; i < area.length(); i++) {
			char ch = area.charAt(i);
			if (quote != 0) {
				if (ch == quote)
					quote = 0;
			} else if (ch == '\'' || ch == '"')
				quote = ch;
			else if ((ch == ',' || ch == ';') && (i + 1 == area.length() || area.charAt(i + 1) == ' ')) {
				out.append(' ');
				count++;
				continue;
			}
			out.append(ch);
		}
		if (count == 0)
			return line;
		changes.add(new Change("SEPARATOR_COMMA_REMOVED", lineNo, count + " separator comma(s) removed"));
		return line.substring(0, Math.min(CODE_START, line.length())) + out + slice(line, CODE_END, Integer.MAX_VALUE);
	}

	/** A lone '.' right after a sentence that already ended with '.' is an empty sentence,
	 *  unless the previous period terminated a COPY/REPLACE directive (whose '.' is consumed
	 *  by the preprocessor, leaving the expanded copybook in need of that trailing '.'). */
	private static void removeEmptySentences(List<String> lines, List<Change> changes) {
		boolean previousEndsWithPeriod = false;
		boolean previousWasDirective = false;
		boolean inDirective = false;
		for (int i = 0; i < lines.size(); i++) {
			String code = codeArea(lines.get(i)).trim();
			if (code.isEmpty())
				continue;
			String upper = code.toUpperCase(Locale.ROOT);
			if (upper.matches("^(COPY|REPLACE)\\b.*"))
				inDirective = true;
			if (code.equals(".") && previousEndsWithPeriod && !previousWasDirective) {
				lines.set(i, commentOut(lines.get(i)));
				changes.add(new Change("EMPTY_SENTENCE_REMOVED", i + 1, "empty sentence (extra period) removed"));
				continue;
			}
			boolean ends = code.endsWith(".");
			previousWasDirective = inDirective && ends;
			if (ends)
				inDirective = false;
			previousEndsWithPeriod = ends;
		}
	}

	/**
	 * CobolParser's Paragraph() rule treats a standalone `EXIT.` as ending the paragraph,
	 * rejecting any statements that follow it before the next paragraph/section header
	 * (e.g. `EDIT-DATE-LE-EXIT. EXIT . SET WS-EDIT-DATE-IS-VALID TO TRUE .`).
	 * In COBOL, standalone `EXIT` is a no-op, so rewriting a non-terminal `EXIT` to `CONTINUE`
	 * preserves control flow and paragraph labels identically.
	 */
	private static void rewriteNonTerminalExitStatements(List<String> lines, List<Change> changes) {
		for (int i = 0; i < lines.size(); i++) {
			String area = codeArea(lines.get(i));
			String trimmed = area.trim();
			if (!trimmed.toUpperCase(Locale.ROOT).matches("^EXIT(\\s*\\.)?$"))
				continue;
			int afterDotIdx = i + 1;
			if (!trimmed.endsWith(".")) {
				while (afterDotIdx < lines.size() && codeArea(lines.get(afterDotIdx)).trim().isEmpty())
					afterDotIdx++;
				if (afterDotIdx >= lines.size() || !codeArea(lines.get(afterDotIdx)).trim().equals("."))
					continue;
				afterDotIdx++;
			}
			int nextStmtIdx = afterDotIdx;
			while (nextStmtIdx < lines.size() && codeArea(lines.get(nextStmtIdx)).trim().isEmpty())
				nextStmtIdx++;
			if (nextStmtIdx >= lines.size())
				continue;
			String nextUpper = codeArea(lines.get(nextStmtIdx)).trim().toUpperCase(Locale.ROOT);
			if (nextUpper.matches("^END\\s+PROGRAM\\b.*"))
				continue;
			// Paragraph or section header: single identifier (plus optional SECTION) ending with '.'
			// whose first word is not a COBOL statement verb.
			Matcher hdr = Pattern.compile("^([A-Z0-9-]+)(?:\\s+SECTION)?\\s*\\.$").matcher(nextUpper);
			if (hdr.matches() && !STATEMENT_VERBS.contains(hdr.group(1)))
				continue;
			String replaced = area.replaceFirst("(?i)\\bEXIT\\b", "CONTINUE").replaceAll("\\s+$", "");
			if (replaced.length() <= CODE_END - CODE_START) {
				lines.set(i, withArea(lines.get(i), replaced));
				changes.add(new Change("NON_TERMINAL_EXIT_REWRITTEN", i + 1,
						"non-terminal EXIT rewritten to CONTINUE before following statement"));
			}
		}
	}

	private static final Pattern BLOCK = Pattern.compile("(?is)\\bEXEC\\s+CICS\\b(.*?)\\bEND-EXEC\\b");
	private static final Pattern EIB = Pattern.compile("(?i)\\bEIB[A-Z0-9]+\\b");

	public static Result normalize(String source) {
		String eol = source.contains("\r\n") ? "\r\n" : "\n";
		String[] original = source.split("\r?\n", -1);
		List<Change> changes = new ArrayList<Change>();
		List<String> working = new ArrayList<String>();
		// Inside EXEC SQL ... END-EXEC a comma separates columns and host variables: it is SQL, and
		// dropping it turned INTO :A, :B into a host variable with an indicator.
		boolean inSql = false;
		for (int i = 0; i < original.length; i++) {
			String area = codeArea(original[i]).toUpperCase(Locale.ROOT);
			boolean startsSql = area.matches(".*\\bEXEC\\s+SQL\\b.*");
			boolean sqlLine = inSql || startsSql;
			String line = inlineDfhresp(original[i], i + 1, changes);
			working.add(sqlLine ? line : removeSeparatorCommas(line, i + 1, changes));
			if (startsSql)
				inSql = true;
			if (inSql && area.matches(".*\\bEND-EXEC\\b.*"))
				inSql = false;
		}
		removeEmptyInputOutputSection(working, changes);
		renameDuplicateParagraphs(working, changes);
		wrapCompoundWhenConditions(working, changes);
		rewriteChannelMnemonics(working, changes);
		removeIsolationClauses(working, changes);
		expandParenthesizedComparisons(working, changes);
		rewriteTrimFunction(working, changes);
		rewriteNumvalCFunctions(working, changes);
		rewriteSetAddressOf(working, changes);
		rewriteLevel78Constants(working, changes);

		// Code areas joined with '\n', so a block spanning lines is one match and a stream offset
		// maps straight back to (line, column).
		List<String> areas = new ArrayList<String>();
		int[] lineStart = new int[working.size()];
		int offset = 0;
		StringBuilder stream = new StringBuilder();
		for (int i = 0; i < working.size(); i++) {
			String area = codeArea(working.get(i));
			areas.add(area);
			lineStart[i] = offset;
			offset += area.length() + 1;
			if (i > 0)
				stream.append('\n');
			stream.append(area);
		}

		List<String> output = new ArrayList<String>();
		Map<String, String> hoistDecls = new TreeMap<String, String>();
		List<CicsCommand> cicsCommands = new ArrayList<CicsCommand>();
		int cursor = 0;
		Matcher m = BLOCK.matcher(stream);
		while (m.find()) {
			int[] start = locate(lineStart, m.start());
			int[] end = locate(lineStart, m.end());
			String body = m.group(1);
			if (isSyntheticCicsToken(body)) {
				continue;
			}
			for (; cursor < start[0]; cursor++)
				output.add(working.get(cursor));
			String prefix = slice(areas.get(start[0]), 0, start[1]);
			String suffix = slice(areas.get(end[0]), end[1], Integer.MAX_VALUE);
			StringBuilder origBlock = new StringBuilder();
			for (int l = start[0]; l <= end[0]; l++) {
				if (l > start[0])
					origBlock.append('\n');
				origBlock.append(working.get(l));
				output.add(commentOut(working.get(l)));
			}

			String cmdId = CicsCommandRegistry.nextId();
			CicsCommand cmd = parseCicsCommand(cmdId, body, start[0] + 1, origBlock.toString());
			CicsCommandRegistry.register(cmd);
			cicsCommands.add(cmd);
			if (cmd.getOperation() == CicsCommand.OperationType.HANDLE_CONDITION
					|| cmd.getOperation() == CicsCommand.OperationType.HANDLE_ABEND)
				CicsCommandRegistry.markHandlersUsed();

			int indent = prefix.trim().isEmpty() ? start[1] : prefix.length() - prefix.replaceAll("^\\s+", "").length();
			String lead = prefix.trim();
			if (!lead.isEmpty())
				output.addAll(layout(lead, indent, 0));
			String tail = suffix.trim();
			String tailText = tail.startsWith(".") ? tail : tail.isEmpty() ? "" : " " + tail;
			// Emit a minimal grammar-safe EXEC CICS LOAD token carrying cmdId; Cobol2Java resolves cmdId
			// from CicsCommandRegistry and generates the full typed CICS Java implementation.
			output.addAll(layout("EXEC CICS LOAD PROGRAM('" + cmdId + "')", indent, "EXEC-CICS".length() - "EXEC".length()));
			output.addAll(layout("END-EXEC" + tailText, indent, 0));
			changes.add(new Change("CICS_COMMAND_PRESERVED", start[0] + 1,
					"Preserved EXEC CICS " + cmd.getOperation() + " as " + cmdId));
			cursor = end[0] + 1;
		}
		for (; cursor < working.size(); cursor++)
			output.add(working.get(cursor));
		removeEmptySentences(output, changes);
		rewriteNonTerminalExitStatements(output, changes);

		boolean usesEib = false;
		for (String a : areas)
			if (EIB.matcher(a).find())
				usesEib = true;
		boolean needsSupport = usesEib || !hoistDecls.isEmpty();
		if (needsSupport) {
			for (int i = 0; i < output.size(); i++) {
				if (codeArea(output.get(i)).matches("(?i)^\\s*WORKING-STORAGE\\s+SECTION\\s*\\..*")) {
					output.add(i + 1, "       COPY " + SUPPORT_COPYBOOK_NAME + ".");
					changes.add(new Change("STUB_INJECTED", i + 1, "COPY " + SUPPORT_COPYBOOK_NAME + " injected"));
					break;
				}
			}
		}
		return new Result(String.join(eol, output), changes, needsSupport, hoistDecls, cicsCommands);
	}

	private static boolean isSyntheticCicsToken(String body) {
		if (body == null)
			return false;
		String normalized = body.replaceAll("\\s+", " ").trim().toUpperCase(Locale.ROOT);
		return normalized.matches("LOAD\\s+PROGRAM\\s*\\(\\s*'CICS\\d+'\\s*\\)");
	}

	private static CicsCommand parseCicsCommand(String id, String body, int sourceLine, String originalSource) {
		List<Option> parsed = parseOptions(body);
		Map<String, String> options = new LinkedHashMap<String, String>();
		Set<String> flags = new LinkedHashSet<String>();
		for (int i = 0; i < parsed.size(); i++) {
			Option o = parsed.get(i);
			String name = OPTION_ALIASES.containsKey(o.name) ? OPTION_ALIASES.get(o.name) : o.name;
			if (o.arg == null) {
				flags.add(name);
			} else {
				options.put(name, o.arg);
			}
		}
		String verb = parsed.isEmpty() ? "UNKNOWN" : parsed.get(0).name;
		String second = parsed.size() > 1 ? parsed.get(1).name : "";
		CicsCommand.OperationType op = classifyOperation(verb, second, options, flags);
		return new CicsCommand(id, op, verb + (second.isEmpty() ? "" : " " + second),
				sourceLine, originalSource, options, flags);
	}

	private static CicsCommand.OperationType classifyOperation(
			String verb, String second, Map<String, String> options, Set<String> flags) {
		switch (verb) {
		case "SEND":
			if (options.containsKey("MAP")) return CicsCommand.OperationType.SEND_MAP;
			if (flags.contains("CONTROL")) return CicsCommand.OperationType.SEND_CONTROL;
			return CicsCommand.OperationType.SEND_TEXT;
		case "RECEIVE":
			return options.containsKey("MAP") ? CicsCommand.OperationType.RECEIVE_MAP : CicsCommand.OperationType.UNKNOWN;
		case "READ": return CicsCommand.OperationType.READ;
		case "WRITE": return CicsCommand.OperationType.WRITE;
		case "REWRITE": return CicsCommand.OperationType.REWRITE;
		case "DELETE": return CicsCommand.OperationType.DELETE;
		case "STARTBR": return CicsCommand.OperationType.STARTBR;
		case "READNEXT": return CicsCommand.OperationType.READNEXT;
		case "READPREV": return CicsCommand.OperationType.READPREV;
		case "ENDBR": return CicsCommand.OperationType.ENDBR;
		case "RETURN": return CicsCommand.OperationType.RETURN;
		case "XCTL": return CicsCommand.OperationType.XCTL;
		case "LINK": return CicsCommand.OperationType.LINK;
		case "LOAD": return CicsCommand.OperationType.LOAD;
		case "READQ": return CicsCommand.OperationType.READQ;
		case "WRITEQ": return CicsCommand.OperationType.WRITEQ;
		case "DELETEQ": return CicsCommand.OperationType.DELETEQ;
		case "SYNCPOINT":
			return flags.contains("ROLLBACK") ? CicsCommand.OperationType.ROLLBACK : CicsCommand.OperationType.SYNCPOINT;
		case "ROLLBACK": return CicsCommand.OperationType.ROLLBACK;
		case "ASSIGN": return CicsCommand.OperationType.ASSIGN;
		case "ASKTIME": return CicsCommand.OperationType.ASKTIME;
		case "FORMATTIME": return CicsCommand.OperationType.FORMATTIME;
		case "HANDLE":
			if (flags.contains("AID")) return CicsCommand.OperationType.HANDLE_AID;
			if (flags.contains("CONDITION")) return CicsCommand.OperationType.HANDLE_CONDITION;
			if (flags.contains("ABEND")) return CicsCommand.OperationType.HANDLE_ABEND;
			return CicsCommand.OperationType.UNKNOWN;
		case "IGNORE": return CicsCommand.OperationType.IGNORE_CONDITION;
		case "ABEND": return CicsCommand.OperationType.ABEND;
		case "INQUIRE": return CicsCommand.OperationType.INQUIRE;
		case "ADDRESS": return CicsCommand.OperationType.ADDRESS;
		case "START": return CicsCommand.OperationType.START;
		case "RETRIEVE": return CicsCommand.OperationType.RETRIEVE;
		default: return CicsCommand.OperationType.UNKNOWN;
		}
	}

	public static final String NUMVALC_MARKER = "ALSM$NUMVALC";
	public static final String TEST_NUMVALC_MARKER = "ALSM$TESTNUMVALC";
	private static final Pattern NUMVALC_CALL = Pattern.compile("(?i)\\bFUNCTION\\s+(TEST-NUMVAL-C|TEST-NUMVAL|NUMVAL-C)\\s*\\(");
	private static final Pattern SET_ADDRESS_OF = Pattern.compile("(?i)^(\\s*)SET\\s+ADDRESS\\s+OF\\s+.*$");

	private static void rewriteNumvalCFunctions(List<String> lines, List<Change> changes) {
		for (int i = 0; i < lines.size(); i++) {
			String area = codeArea(lines.get(i));
			Matcher m = NUMVALC_CALL.matcher(area);
			if (!m.find())
				continue;
			StringBuffer out = new StringBuffer();
			m.reset();
			while (m.find()) {
				String fn = m.group(1).toUpperCase(Locale.ROOT);
				String marker = fn.startsWith("TEST-") ? TEST_NUMVALC_MARKER : NUMVALC_MARKER;
				m.appendReplacement(out, Matcher.quoteReplacement("FUNCTION REVERSE(\"" + marker + "\", "));
			}
			m.appendTail(out);
			String rewritten = out.toString();
			if (rewritten.length() <= CODE_END - CODE_START) {
				lines.set(i, withArea(lines.get(i), rewritten));
				changes.add(new Change("INTRINSIC_FUNCTION_REWRITTEN", i + 1, "Rewrote FUNCTION NUMVAL-C/TEST-NUMVAL-C"));
			} else {
				// Wrap after the marker comma onto a second fixed-format line so col-72 bounds are never exceeded
				int splitAt = rewritten.indexOf("\", ");
				if (splitAt > 0 && splitAt + 2 < rewritten.length()) {
					String line1 = rewritten.substring(0, splitAt + 2);
					String indent = rewritten.replaceFirst("^(\\s*).*$", "$1") + "   ";
					String line2 = indent + rewritten.substring(splitAt + 2).trim();
					if (line1.length() <= CODE_END - CODE_START && line2.length() <= CODE_END - CODE_START) {
						lines.set(i, withArea(lines.get(i), line1));
						lines.add(i + 1, withArea("       ", line2));
						changes.add(new Change("INTRINSIC_FUNCTION_REWRITTEN", i + 1, "Rewrote and wrapped FUNCTION NUMVAL-C/TEST-NUMVAL-C"));
						i++;
					}
				}
			}
		}
	}

	private static final Pattern SET_ADDRESS_TARGET = Pattern
			.compile("(?i)^\\s*SET\\s+ADDRESS\\s+OF\\s+([A-Za-z0-9][A-Za-z0-9-]*)\\s+TO\\s+(.*?)\\.?\\s*$");
	private static final Pattern LEVEL_01 = Pattern.compile("(?i)^\\s*01\\s+([A-Za-z0-9][A-Za-z0-9-]*)\\b.*");

	/**
	 * SET ADDRESS OF points a LINKAGE item at storage outside the program (a pointer, or a control block of the
	 * operating system such as the TIOT). Java has no such storage, so the item is bound to storage that holds
	 * nothing: it reads as binary zeros, which is how a walk over a control-block chain (PERFORM UNTIL
	 * END-OF-TIOT) ends at once instead of running forever over blanks. A SET ... TO ADDRESS OF x, the way a CICS
	 * program reaches its COMMAREA, is left alone.
	 */
	private static void rewriteSetAddressOf(List<String> lines, List<Change> changes) {
		Set<String> linkage = linkageRecords(lines);
		for (int i = 0; i < lines.size(); i++) {
			String area = codeArea(lines.get(i));
			Matcher m = SET_ADDRESS_OF.matcher(area);
			if (!m.matches())
				continue;
			String indent = m.group(1);
			String tail = area.trim().endsWith(".") ? "." : "";
			Matcher target = SET_ADDRESS_TARGET.matcher(area);
			boolean emptyStorage = target.matches() && linkage.contains(target.group(1).toUpperCase(Locale.ROOT))
					&& !target.group(2).trim().toUpperCase(Locale.ROOT).startsWith("ADDRESS");
			lines.set(i, withArea(lines.get(i), emptyStorage
					? indent + "MOVE LOW-VALUES TO " + target.group(1) + tail
					: indent + "CONTINUE" + tail));
			changes.add(new Change("UNSUPPORTED_POINTER_SET", i + 1, emptyStorage
					? "SET ADDRESS OF pointer statement replaced: the item has no storage outside the program and reads as low-values"
					: "SET ADDRESS OF pointer statement neutralized"));
		}
	}

	/** Names of the 01-level records of the LINKAGE SECTION. */
	private static Set<String> linkageRecords(List<String> lines) {
		Set<String> names = new HashSet<String>();
		boolean inLinkage = false;
		for (String line : lines) {
			String area = codeArea(line);
			String upper = area.trim().toUpperCase(Locale.ROOT);
			if (upper.startsWith("LINKAGE SECTION"))
				inLinkage = true;
			else if (upper.startsWith("PROCEDURE DIVISION"))
				break;
			else if (inLinkage) {
				Matcher level = LEVEL_01.matcher(area);
				if (level.matches())
					names.add(level.group(1).toUpperCase(Locale.ROOT));
			}
		}
		return names;
	}

	private static int[] locate(int[] lineStart, int pos) {
		int line = lineStart.length - 1;
		while (line > 0 && lineStart[line] > pos)
			line--;
		return new int[] { line, pos - lineStart[line] };
	}

	/** Working-storage support copybook: a DFHEIBLK stand-in plus any hoisted temps. */
	public static String supportCopybook(Map<String, String> hoists) {
		List<String> lines = new ArrayList<String>(Arrays.asList(
				"      * Generated by ALSM: stand-in for the CICS-supplied EIB and temps",
				"      * used to pass arguments the parser cannot accept inline.",
				"       01  DFHEIBLK.",
				"           05  EIBTIME     PIC S9(7) COMP-3 VALUE 0.",
				"           05  EIBDATE     PIC S9(7) COMP-3 VALUE 0.",
				"           05  EIBTRNID    PIC X(4) VALUE SPACES.",
				"           05  EIBTASKN    PIC S9(7) COMP-3 VALUE 0.",
				"           05  EIBTRMID    PIC X(4) VALUE SPACES.",
				"           05  EIBCPOSN    PIC S9(4) COMP VALUE 0.",
				"           05  EIBCALEN    PIC S9(4) COMP VALUE 0.",
				"           05  EIBAID      PIC X VALUE SPACE.",
				"           05  EIBFN       PIC X(2) VALUE SPACES.",
				"           05  EIBRCODE    PIC X(6) VALUE SPACES.",
				"           05  EIBDS       PIC X(8) VALUE SPACES.",
				"           05  EIBREQID    PIC X(8) VALUE SPACES.",
				"           05  EIBRSRCE    PIC X(8) VALUE SPACES.",
				"           05  EIBRESP     PIC S9(8) COMP VALUE 0.",
				"           05  EIBRESP2    PIC S9(8) COMP VALUE 0."));
		if (!hoists.isEmpty()) {
			lines.add("       01  ALSM-CICS-TEMPS.");
			for (Map.Entry<String, String> h : new TreeMap<String, String>(hoists).entrySet())
				lines.add("           05  " + h.getKey() + " PIC " + h.getValue() + ".");
		}
		return String.join("\n", lines) + "\n";
	}

	/** Minimal DFHAID: attention-identifier constants. Values only need to be distinct. */
	public static String dfhaidStub() {
		List<String> lines = new ArrayList<String>(Arrays.asList(
				"      * Generated by ALSM: stand-in for the CICS-supplied DFHAID.",
				"       01  DFHAID.",
				"           02  DFHNULL   PIC X VALUE LOW-VALUE.",
				"           02  DFHENTER  PIC X VALUE QUOTE.",
				"           02  DFHCLEAR  PIC X VALUE '_'.",
				"           02  DFHPEN    PIC X VALUE '='.",
				"           02  DFHOPID   PIC X VALUE 'W'.",
				"           02  DFHMSRE   PIC X VALUE 'X'.",
				"           02  DFHSTRF   PIC X VALUE 'h'.",
				"           02  DFHTRIG   PIC X VALUE '\"'.",
				"           02  DFHPA1    PIC X VALUE '%'.",
				"           02  DFHPA2    PIC X VALUE '>'.",
				"           02  DFHPA3    PIC X VALUE ','."));
		String[] pf = { "1", "2", "3", "4", "5", "6", "7", "8", "9", ":", "#", "@", "A", "B", "C", "D", "E", "F", "G",
				"H", "I", "[", ".", "<" };
		for (int i = 0; i < pf.length; i++)
			lines.add("           02  DFHPF" + padEnd(String.valueOf(i + 1), 5) + " PIC X VALUE '" + pf[i] + "'.");
		return String.join("\n", lines) + "\n";
	}

	/** Minimal DFHBMSCA: BMS attribute / colour constants (opaque flags in converted Java). */
	public static String dfhbmscaStub() {
		String[][] values = { { "DFHBMPEM", "SPACE" }, { "DFHBMPNL", "SPACE" }, { "DFHBMASK", "'0'" },
				{ "DFHBMUNP", "SPACE" }, { "DFHBMUNN", "'&'" }, { "DFHBMPRO", "'-'" }, { "DFHBMBRY", "'H'" },
				{ "DFHBMDAR", "'<'" }, { "DFHBMFSE", "'A'" }, { "DFHBMPRF", "'/'" }, { "DFHBMASF", "'1'" },
				{ "DFHBMASB", "'8'" }, { "DFHBMEOF", "SPACE" }, { "DFHBMCUR", "SPACE" }, { "DFHBMEC", "SPACE" },
				{ "DFHBMFLG", "SPACE" }, { "DFHBMDET", "HIGH-VALUE" }, { "DFHSA", "SPACE" }, { "DFHCOLOR", "SPACE" },
				{ "DFHPS", "SPACE" }, { "DFHHLT", "SPACE" }, { "DFH3270", "SPACE" }, { "DFHVAL", "'A'" },
				{ "DFHOUTLN", "'B'" }, { "DFHBKTRN", "SPACE" }, { "DFHALL", "LOW-VALUE" }, { "DFHERROR", "SPACE" },
				{ "DFHDFT", "HIGH-VALUE" }, { "DFHDFCOL", "LOW-VALUE" }, { "DFHBLUE", "'1'" }, { "DFHRED", "'2'" },
				{ "DFHPINK", "'3'" }, { "DFHGREEN", "'4'" }, { "DFHTURQ", "'5'" }, { "DFHYELLO", "'6'" },
				{ "DFHNEUTR", "'7'" }, { "DFHBASE", "LOW-VALUE" }, { "DFHDFHI", "LOW-VALUE" }, { "DFHBLINK", "'1'" },
				{ "DFHREVRS", "'2'" }, { "DFHUNDLN", "'4'" }, { "DFHMFIL", "SPACE" }, { "DFHMENT", "SPACE" },
				{ "DFHMFE", "SPACE" }, { "DFHUNNOD", "'('" }, { "DFHUNIMD", "'I'" }, { "DFHUNNUM", "'J'" },
				{ "DFHUNNUB", "'Q'" }, { "DFHUNINT", "'R'" }, { "DFHUNNON", "')'" }, { "DFHPROTI", "'Y'" },
				{ "DFHPROTN", "'%'" } };
		List<String> lines = new ArrayList<String>(Arrays.asList(
				"      * Generated by ALSM: stand-in for the CICS-supplied DFHBMSCA.", "       01  DFHBMSCA."));
		for (String[] v : values)
			lines.add("           02  " + padEnd(v[0], 9) + " PIC X VALUE " + v[1] + ".");
		return String.join("\n", lines) + "\n";
	}

	/** Minimal SQLCA, the DB2 communication area every embedded-SQL program includes. */
	public static String sqlcaStub() {
		return String.join("\n", Arrays.asList(
				"      * Generated by ALSM: stand-in for the DB2-supplied SQLCA.",
				"       01  SQLCA.",
				"           05  SQLCAID     PIC X(8) VALUE 'SQLCA'.",
				"           05  SQLCABC     PIC S9(9) COMP VALUE 136.",
				"           05  SQLCODE     PIC S9(9) COMP VALUE 0.",
				"           05  SQLERRM.",
				"               10  SQLERRML PIC S9(4) COMP VALUE 0.",
				"               10  SQLERRMC PIC X(70) VALUE SPACES.",
				"           05  SQLERRP     PIC X(8) VALUE SPACES.",
				"           05  SQLERRD     PIC S9(9) COMP OCCURS 6 TIMES.",
				"           05  SQLWARN.",
				"               10  SQLWARN0 PIC X VALUE SPACE.",
				"               10  SQLWARN1 PIC X VALUE SPACE.",
				"               10  SQLWARN2 PIC X VALUE SPACE.",
				"               10  SQLWARN3 PIC X VALUE SPACE.",
				"               10  SQLWARN4 PIC X VALUE SPACE.",
				"               10  SQLWARN5 PIC X VALUE SPACE.",
				"               10  SQLWARN6 PIC X VALUE SPACE.",
				"               10  SQLWARN7 PIC X VALUE SPACE.",
				"           05  SQLSTATE    PIC X(5) VALUE '00000'.")) + "\n";
	}

	/** Stub copybooks for system members a project never ships, keyed by name. */
	public static Map<String, String> systemStubs(Map<String, String> hoists, boolean needsSupport) {
		Map<String, String> stubs = new LinkedHashMap<String, String>();
		stubs.put("DFHAID", dfhaidStub());
		stubs.put("DFHBMSCA", dfhbmscaStub());
		stubs.put("SQLCA", sqlcaStub());
		if (needsSupport)
			stubs.put(SUPPORT_COPYBOOK_NAME, supportCopybook(hoists));
		return Collections.unmodifiableMap(stubs);
	}
}
