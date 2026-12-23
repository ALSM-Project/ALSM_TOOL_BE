package jp.co.alsm.config;

import java.lang.reflect.InvocationTargetException;
import java.lang.reflect.Method;
import java.math.BigDecimal;

import org.springframework.batch.core.step.tasklet.Tasklet;
import org.springframework.context.ApplicationContext;
import org.springframework.util.ClassUtils;

/**
 * Runs CALL 'PROGRAM' USING a b c and CALL WS-NAME USING ... for the converted programs.
 *
 * <p>A called program is the Tasklet bean named after its PROGRAM-ID (CSUTLDTC -> CsutldtcTasklet),
 * found in the Spring context when the call is made, so a dynamic CALL resolves the name held in a
 * data item at run time. The callee's call__(Object[]) entry point copies the arguments into its
 * LINKAGE items, runs, and writes them back into the same array; the caller then copies each value
 * back into its own item, which is how COBOL's call by reference behaves.
 */
public final class CallSupport {

	private CallSupport() {
	}

	private static final ThreadLocal<Integer> RETURN_CODE = ThreadLocal.withInitial(() -> 0);

	/** RETURN-CODE is shared by a program and the ones it CALLs. */
	public static int returnCode() {
		return RETURN_CODE.get();
	}

	public static void returnCode(int value) {
		RETURN_CODE.set(value);
	}

	/** True when CALL name can run: ON EXCEPTION is for the case where it cannot. */
	public static boolean available(String program) {
		String name = program == null ? "" : program.trim();
		if (name.equalsIgnoreCase("CEE3ABD") || name.equalsIgnoreCase("ILBOABN0"))
			return true;
		Object target = find(name);
		if (target == null)
			return false;
		try {
			target.getClass().getMethod("call__", Object[].class);
			return true;
		} catch (NoSuchMethodException e) {
			return false;
		}
	}

	public static void call(String program, Object[] arguments) {
		String name = program == null ? "" : program.trim();
		// IBM Language Environment's abend service: the program asked to end abnormally.
		if (name.equalsIgnoreCase("CEE3ABD") || name.equalsIgnoreCase("ILBOABN0"))
			throw new IllegalStateException("COBOL program ended abnormally (CALL " + name.toUpperCase()
					+ (arguments.length > 0 ? ", abend code " + asString(arguments[0]).trim() : "") + ")");
		Object target = find(name);
		if (target == null)
			throw new UnsupportedOperationException("COBOL program " + name + " is not part of this application");
		Method entry;
		try {
			entry = target.getClass().getMethod("call__", Object[].class);
		} catch (NoSuchMethodException e) {
			throw new UnsupportedOperationException("COBOL program " + name + " was not converted, so it cannot be called");
		}
		try {
			entry.invoke(target, (Object) arguments);
		} catch (InvocationTargetException e) {
			Throwable cause = e.getCause();
			if (cause instanceof RuntimeException)
				throw (RuntimeException) cause;
			throw new IllegalStateException("CALL " + name + " failed", cause);
		} catch (IllegalAccessException e) {
			throw new IllegalStateException("CALL " + name + " failed", e);
		}
	}

	private static String normalized(String text) {
		return text.replaceAll("[^A-Za-z0-9]", "").toLowerCase();
	}

	private static Object find(String program) {
		ApplicationContext context = ApplicationContextProvider.getInstance().getApplicationContext();
		if (context == null || program.isEmpty())
			return null;
		String wanted = normalized(program) + "tasklet";
		for (String bean : context.getBeanNamesForType(Tasklet.class)) {
			if (bean.startsWith("scopedTarget."))
				continue;
			Class<?> type = context.getType(bean);
			if (type != null && ClassUtils.getUserClass(type).getSimpleName().toLowerCase().equals(wanted))
				return context.getBean(bean);
		}
		return null;
	}

	// ------------------------------------------------- values passed between caller and callee

	public static String asString(Object value) {
		return value == null ? "" : value.toString();
	}

	public static BigDecimal asBigDecimal(Object value) {
		if (value instanceof BigDecimal)
			return (BigDecimal) value;
		if (value instanceof Number)
			return new BigDecimal(value.toString());
		String text = asString(value).trim();
		if (text.isEmpty())
			return BigDecimal.ZERO;
		try {
			return new BigDecimal(text);
		} catch (NumberFormatException e) {
			return BigDecimal.ZERO;
		}
	}

	/**
	 * Stores a number the way a PIC S9(i)V9(s) item holds it: decimals beyond the picture are cut (never rounded),
	 * high-order digits that do not fit are dropped, and the sign is lost when the picture is unsigned.
	 */
	public static BigDecimal fit(BigDecimal value, int intDigits, int scale, boolean signed, Object current) {
		if (value != null && jp.co.alsm.common.SizeError.active()) {
			java.math.BigInteger unscaled = value.setScale(scale, java.math.RoundingMode.DOWN).unscaledValue();
			if (unscaled.abs().compareTo(java.math.BigInteger.TEN.pow(intDigits + scale)) >= 0) {
				// SIZE ERROR: the receiving item keeps its value.
				jp.co.alsm.common.SizeError.flag();
				return fit(asBigDecimal(current), intDigits, scale, signed);
			}
		}
		return fit(value, intDigits, scale, signed);
	}

	public static BigDecimal fit(BigDecimal value, int intDigits, int scale, boolean signed) {
		if (value == null)
			return BigDecimal.ZERO.setScale(scale);
		java.math.BigInteger unscaled = value.setScale(scale, java.math.RoundingMode.DOWN).unscaledValue();
		java.math.BigInteger limit = java.math.BigInteger.TEN.pow(intDigits + scale);
		java.math.BigInteger kept = unscaled.abs().mod(limit);
		boolean negative = signed && unscaled.signum() < 0;
		return new BigDecimal(negative ? kept.negate() : kept, scale);
	}

	/**
	 * DISPLAY of a numeric DISPLAY / COMP / COMP-3 item as GnuCOBOL prints it: every digit of the picture (leading
	 * zeros kept), a decimal point where the picture has V, and a leading + or - when the picture is signed.
	 */
	public static String display(Object value, int intDigits, int scale, boolean signed) {
		BigDecimal fitted = fit(asBigDecimal(value), intDigits, scale, signed);
		String digits = fitted.unscaledValue().abs().toString();
		int total = intDigits + scale;
		StringBuilder text = new StringBuilder(total + 2);
		if (signed)
			text.append(fitted.signum() < 0 ? '-' : '+');
		for (int i = digits.length(); i < total; i++)
			text.append('0');
		text.append(digits);
		if (scale > 0)
			text.insert(text.length() - scale, '.');
		return text.toString();
	}

	/** The PARM string of a job as a program receives it: a two-byte length (big endian) and then the text. */
	public static String parm(String text) {
		String value = text == null ? "" : text;
		return "" + (char) ((value.length() >> 8) & 0xff) + (char) (value.length() & 0xff) + value;
	}

	/** A record read into the first bytes of a record area: the bytes past it keep their current content. */
	public static String overlay(String current, String read) {
		if (read == null)
			return current;
		if (current == null || current.length() <= read.length())
			return read;
		return read + current.substring(read.length());
	}

	/**
	 * Characters from..to (0-based, to exclusive; -1 = to the end) of the text of a group, as in GROUP(start:length).
	 * A group shorter than the range reads as spaces beyond its end, as the storage of the item would.
	 */
	public static String slice(Object value, int from, int to) {
		String text = value == null ? "" : value.toString();
		int start = Math.max(from, 0);
		int end = to < 0 ? Math.max(text.length(), start) : Math.max(to, start);
		if (text.length() >= end)
			return text.substring(start, end);
		StringBuilder out = new StringBuilder(end).append(text);
		while (out.length() < end)
			out.append(' ');
		return out.substring(start, end);
	}

	/** The digits of a formatted signed number: without its leading sign character. */
	public static String unsigned(String text) {
		return text != null && !text.isEmpty() && (text.charAt(0) == '+' || text.charAt(0) == '-') ? text.substring(1) : text;
	}

	/** MOVE x TO GROUP(start:length): the group's text with characters from..to (to -1 = end) replaced by the value. */
	public static String splice(String text, Object value, int from, int to) {
		String base = text == null ? "" : text;
		int start = Math.max(from, 0);
		int end = to < 0 ? Math.max(base.length(), start) : Math.max(to, start);
		return new jp.co.alsm.helper.CobolString(base).refMod(value == null ? "" : value.toString(), start, end).toString();
	}

	/** The value of a MOVE to PIC X(length): padded with spaces on the right, or cut to the length. */
	public static String alnum(String value, int length) {
		String text = value == null ? "" : value;
		if (text.length() == length)
			return text;
		if (text.length() > length)
			return text.substring(0, length);
		StringBuilder out = new StringBuilder(length).append(text);
		while (out.length() < length)
			out.append(' ');
		return out.toString();
	}

	/**
	 * DISPLAY of a COMP-5 item as GnuCOBOL prints it: the sign (when signed) and the scaled integer with as many digits
	 * as the field's bytes can hold (3, 5, 10 or 20), no decimal point.
	 */
	public static String displayNative(Object value, int scale, int bytes, boolean signed) {
		java.math.BigInteger unscaled = asBigDecimal(value).movePointRight(scale).setScale(0, java.math.RoundingMode.DOWN)
				.toBigInteger();
		int width = bytes <= 1 ? 3 : bytes == 2 ? 5 : bytes <= 4 ? 10 : 20;
		StringBuilder text = new StringBuilder();
		if (signed)
			text.append(unscaled.signum() < 0 ? '-' : '+');
		String digits = unscaled.abs().toString();
		for (int i = digits.length(); i < width; i++)
			text.append('0');
		return text.append(digits).toString();
	}

	public static int asInt(Object value) {
		return value instanceof Number ? ((Number) value).intValue() : asBigDecimal(value).intValue();
	}

	public static long asLong(Object value) {
		return value instanceof Number ? ((Number) value).longValue() : asBigDecimal(value).longValue();
	}

	public static double asDouble(Object value) {
		return value instanceof Number ? ((Number) value).doubleValue() : asBigDecimal(value).doubleValue();
	}
}
