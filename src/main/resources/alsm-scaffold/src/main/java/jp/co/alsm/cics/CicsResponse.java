package jp.co.alsm.cics;

/**
 * Standard CICS EIBRESP condition codes.
 */
public final class CicsResponse {

	public static final int NORMAL = 0;
	public static final int ERROR = 1;
	public static final int EOF = 4;
	public static final int FILENOTFOUND = 12;
	public static final int NOTFND = 13;
	public static final int DUPREC = 14;
	public static final int DUPKEY = 15;
	public static final int INVREQ = 16;
	public static final int IOERR = 17;
	public static final int NOSPACE = 18;
	public static final int NOTOPEN = 19;
	public static final int ENDFILE = 20;
	public static final int ILLOGIC = 21;
	public static final int LENGERR = 22;
	public static final int QZERO = 23;
	public static final int ITEMERR = 26;
	public static final int PGMIDERR = 27;
	public static final int TRANSIDERR = 28;
	public static final int ENDDATA = 29;
	public static final int MAPFAIL = 36;
	public static final int QIDERR = 44;
	public static final int ROLLEDBACK = 82;
	public static final int DISABLED = 84;
	public static final int LOCKED = 100;
	public static final int RECORDBUSY = 101;

	private CicsResponse() {
	}
}
