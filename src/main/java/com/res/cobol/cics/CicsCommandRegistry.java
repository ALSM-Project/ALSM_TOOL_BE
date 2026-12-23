package com.res.cobol.cics;

import java.util.ArrayList;
import java.util.Collections;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;
import java.util.concurrent.ConcurrentHashMap;
import java.util.concurrent.atomic.AtomicInteger;

/**
 * Thread-safe registry of typed CICS commands extracted by CicsNormalizer so Cobol2Java and
 * ProjectConverter can access full CICS command metadata without altering generated JavaCC parser classes.
 */
public final class CicsCommandRegistry {

	private static final AtomicInteger NEXT_SEQ = new AtomicInteger(1);
	private static final Map<String, CicsCommand> COMMANDS_BY_ID = new ConcurrentHashMap<String, CicsCommand>();
	private static final ThreadLocal<List<CicsCommand>> CURRENT_PROGRAM_COMMANDS =
			new ThreadLocal<List<CicsCommand>>() {
				@Override
				protected List<CicsCommand> initialValue() {
					return new ArrayList<CicsCommand>();
				}
			};

	private CicsCommandRegistry() {
	}

	public static String nextId() {
		int seq = NEXT_SEQ.getAndIncrement();
		return "CICS" + seq;
	}

	public static void register(CicsCommand command) {
		if (command != null && command.getId() != null) {
			COMMANDS_BY_ID.put(command.getId().toUpperCase(), command);
		}
	}

	public static void registerAll(List<CicsCommand> commands) {
		if (commands == null) return;
		for (CicsCommand cmd : commands) {
			register(cmd);
		}
	}

	public static CicsCommand get(String id) {
		if (id == null) return null;
		return COMMANDS_BY_ID.get(id.toUpperCase());
	}

	public static boolean isSyntheticToken(String programLiteral) {
		if (programLiteral == null) return false;
		String clean = programLiteral.trim().replaceAll("^['\"]|['\"]$", "").toUpperCase();
		return clean.matches("CICS\\d+") && COMMANDS_BY_ID.containsKey(clean);
	}

	public static CicsCommand resolveToken(String programLiteral) {
		if (programLiteral == null) return null;
		String clean = programLiteral.trim().replaceAll("^['\"]|['\"]$", "").toUpperCase();
		return COMMANDS_BY_ID.get(clean);
	}

	private static final ThreadLocal<Boolean> HANDLERS_USED = new ThreadLocal<Boolean>() {
		@Override
		protected Boolean initialValue() {
			return Boolean.FALSE;
		}
	};

	/** The program being translated has EXEC CICS HANDLE CONDITION / HANDLE ABEND. */
	public static void markHandlersUsed() {
		HANDLERS_USED.set(Boolean.TRUE);
	}

	public static boolean currentProgramUsesHandlers() {
		return HANDLERS_USED.get();
	}

	public static void beginProgram() {
		CURRENT_PROGRAM_COMMANDS.get().clear();
		HANDLERS_USED.set(Boolean.FALSE);
	}

	public static void recordForCurrentProgram(CicsCommand command) {
		if (command != null) {
			CURRENT_PROGRAM_COMMANDS.get().add(command);
		}
	}

	public static List<CicsCommand> getCurrentProgramCommands() {
		return Collections.unmodifiableList(new ArrayList<CicsCommand>(CURRENT_PROGRAM_COMMANDS.get()));
	}

	public static void clearCurrentProgram() {
		CURRENT_PROGRAM_COMMANDS.get().clear();
	}
}
