package jp.co.alsm.cics;

/**
 * Non-local control flow exception for CICS RETURN, XCTL, and ABEND so a CICS program
 * terminates its current execution turn cleanly instead of falling through to subsequent lines.
 */
public final class CicsControlFlowException extends RuntimeException {

	private static final long serialVersionUID = 1L;

	public enum Kind {
		RETURN,
		XCTL,
		ABEND
	}

	private final Kind kind;
	private final String target;
	private final String commarea;
	private final String abcode;

	private CicsControlFlowException(Kind kind, String target, String commarea, String abcode) {
		super("CICS " + kind + (target != null ? " -> " + target : "") + (abcode != null ? " ABEND=" + abcode : ""),
				null, false, false);
		this.kind = kind;
		this.target = target;
		this.commarea = commarea;
		this.abcode = abcode;
	}

	public static CicsControlFlowException returnControl(String transid, String commarea) {
		return new CicsControlFlowException(Kind.RETURN, transid, commarea, null);
	}

	public static CicsControlFlowException xctl(String program, String commarea) {
		return new CicsControlFlowException(Kind.XCTL, program, commarea, null);
	}

	public static CicsControlFlowException abend(String abcode) {
		return new CicsControlFlowException(Kind.ABEND, null, null, abcode);
	}

	public Kind getKind() { return kind; }
	public String getTarget() { return target; }
	public String getCommarea() { return commarea; }
	public String getAbcode() { return abcode; }
}
