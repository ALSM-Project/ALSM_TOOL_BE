package jp.co.alsm.helper;

import java.math.BigDecimal;
import java.math.BigInteger;
import java.math.RoundingMode;

/**
 * MOVE of a number to a numeric-edited item (PIC -ZZZ,ZZZ,ZZ9.99, $$,$$9.99, +999, ZZ9CR ...): zero suppression,
 * fixed and floating insertion of + - $, insertion characters (, . B 0 /), CR / DB and * check protection.
 * The result is exactly as long as the picture, as GnuCOBOL stores it.
 */
public final class NumericEdit {

	private NumericEdit() {
	}

	/** True when the picture has the editing symbols of a numeric-edited item (not a plain 9 / S9 / X picture). */
	public static boolean isNumericEdited(String picture) {
		if (picture == null)
			return false;
		String p = expand(picture.toUpperCase());
		if (p.isEmpty() || p.charAt(0) == 'X' || p.charAt(0) == 'A' || p.indexOf('X') >= 0)
			return false;
		return p.matches(".*[Z*+\\-$,.B/0].*") || p.contains("CR") || p.contains("DB");
	}

	static String expand(String picture) {
		StringBuilder out = new StringBuilder();
		for (int i = 0; i < picture.length(); i++) {
			char c = picture.charAt(i);
			if (c == '(') {
				int close = picture.indexOf(')', i);
				int times = Integer.parseInt(picture.substring(i + 1, close).trim());
				char last = out.charAt(out.length() - 1);
				for (int k = 1; k < times; k++)
					out.append(last);
				i = close;
			} else {
				out.append(c);
			}
		}
		return out.toString();
	}

	/** The number an edited text stands for (" 1,234.50", "$12.5-", "0.30CR", "*****5.00"): editing is removed again. */
	public static BigDecimal deEdit(String text) {
		if (text == null)
			return BigDecimal.ZERO;
		String upper = text.toUpperCase();
		boolean negative = upper.contains("CR") || upper.contains("DB") || upper.indexOf('-') >= 0;
		StringBuilder digits = new StringBuilder();
		boolean point = false;
		for (int i = 0; i < text.length(); i++) {
			char c = text.charAt(i);
			if (c >= '0' && c <= '9')
				digits.append(c);
			else if (c == '.' && !point) {
				point = true;
				digits.append(c);
			}
		}
		if (digits.length() == 0 || digits.toString().equals("."))
			return BigDecimal.ZERO;
		BigDecimal value = new BigDecimal(digits.toString());
		return negative ? value.negate() : value;
	}

	public static String format(String picture, BigDecimal value) {
		String p = expand(picture.toUpperCase().replace(" ", ""));
		// CR / DB occupy two positions: handle them as one trailing token.
		String tail = "";
		if (p.endsWith("CR") || p.endsWith("DB")) {
			tail = p.substring(p.length() - 2);
			p = p.substring(0, p.length() - 2);
		}
		int n = p.length();
		boolean negative = value.signum() < 0;

		// Decimal point: an explicit '.', or the implied V.
		int point = p.indexOf('.');
		int vPos = p.indexOf('V');
		StringBuilder clean = new StringBuilder(p);
		if (vPos >= 0) {
			point = vPos;
		}
		// Which positions take a digit.
		char[] sym = p.toCharArray();
		// floating insertion characters: a run of the same + - $ (insertion chars may sit inside it) of length >= 2
		char floatChar = 0;
		int floatStart = -1, floatEnd = -1;
		for (int i = 0; i < n && floatChar == 0; i++) {
			char c = sym[i];
			if (c == '+' || c == '-' || c == '$') {
				int j = i + 1;
				while (j < n && (sym[j] == c || sym[j] == ',' || sym[j] == '.' && false || sym[j] == 'B' || sym[j] == '/' || sym[j] == '0')) {
					j++;
				}
				int count = 0;
				for (int k = i; k < j; k++)
					if (sym[k] == c)
						count++;
				if (count >= 2) {
					floatChar = c;
					floatStart = i;
					floatEnd = i;
					for (int k = i; k < j; k++)
						if (sym[k] == c)
							floatEnd = k;
				}
			}
		}
		boolean[] isDigit = new boolean[n];
		int intDigits = 0, decDigits = 0;
		for (int i = 0; i < n; i++) {
			char c = sym[i];
			boolean digit = c == '9' || c == 'Z' || c == '*'
					|| (floatChar != 0 && c == floatChar && i >= floatStart && i <= floatEnd && i != floatStart);
			isDigit[i] = digit;
			if (digit) {
				if (point >= 0 && i > point)
					decDigits++;
				else
					intDigits++;
			}
		}
		// The number's digits: truncated to the picture's decimals, high-order digits dropped.
		BigInteger scaled = value.abs().setScale(decDigits, RoundingMode.DOWN).unscaledValue();
		BigInteger limit = BigInteger.TEN.pow(intDigits + decDigits);
		scaled = scaled.mod(limit);
		String digits = scaled.toString();
		while (digits.length() < intDigits + decDigits)
			digits = "0" + digits;
		boolean isZero = scaled.signum() == 0;
		// A negative value that truncates to zero is not negative.
		if (isZero)
			negative = false;

		boolean hasStar = false, hasNine = false;
		for (char c : sym) {
			if (c == '*')
				hasStar = true;
			if (c == '9')
				hasNine = true;
		}
		char fill = hasStar ? '*' : ' ';

		// A zero value in a picture with no 9 at all is blank (or all stars): the whole field.
		boolean allSuppressed = isZero && !hasNine;
		// ... except a zero in a floating or Z picture whose decimal part has no suppressing symbol still prints.
		char[] out = new char[n];
		int d = 0;
		boolean significant = false;
		int signSlot = -1;
		int lastFloat = -1;
		for (int i = 0; i < n; i++) {
			char c = sym[i];
			if (isDigit[i]) {
				char dg = digits.charAt(d++);
				boolean beforePoint = point < 0 || i < point;
				if (c == '9') {
					out[i] = dg;
					significant = true;
				} else {
					// Z, * or a floating position: leading zeros are suppressed.
					boolean zero = dg == '0';
					if (!significant && zero && (beforePoint || !hasNineAfter(sym, i) && true) && !(!beforePoint && !isZero)) {
						out[i] = fill;
					} else if (!significant && zero && !beforePoint && !isZero) {
						out[i] = '0';
						significant = true;
					} else {
						if (!significant && floatChar != 0 && c == floatChar && i > floatStart && signSlot < 0)
							signSlot = i - 1;
						significant = true;
						out[i] = dg;
					}
				}
				if (floatChar != 0 && c == floatChar && i >= floatStart && i <= floatEnd)
					lastFloat = i;
				continue;
			}
			switch (c) {
			case '.':
				out[i] = '.';
				if (!significant && !isZero)
					significant = true;
				break;
			case 'V':
				out[i] = 0;
				break;
			case ',':
			case '/':
			case 'B':
			case '0':
				char ins = c == 'B' ? ' ' : c;
				out[i] = significant ? ins : (c == '0' || c == '/' || c == 'B' ? ins : fill);
				if (!significant && (c == ',' ) && floatChar != 0 && i > floatStart && i < floatEnd)
					out[i] = ' ';
				break;
			case '+':
			case '-':
			case '$':
				if (floatChar != 0 && c == floatChar && i == floatStart) {
					out[i] = ' '; // sign slot: filled below
					lastFloat = Math.max(lastFloat, i);
				} else {
					out[i] = c; // fixed insertion, set below for signs
				}
				break;
			default:
				out[i] = c;
			}
		}
		// Sign / currency characters.
		for (int i = 0; i < n; i++) {
			char c = sym[i];
			if (c != '+' && c != '-' && c != '$')
				continue;
			if (floatChar != 0 && c == floatChar && i >= floatStart && i <= floatEnd)
				continue;
			if (c == '$')
				out[i] = '$';
			else if (c == '+')
				out[i] = negative ? '-' : '+';
			else
				out[i] = negative ? '-' : ' ';
		}
		if (floatChar != 0) {
			char sign = floatChar == '$' ? '$' : floatChar == '+' ? (negative ? '-' : '+') : (negative ? '-' : ' ');
			int slot = signSlot >= 0 ? signSlot : lastFloat;
			// The sign sits immediately left of the first significant digit; the slot must be a float position.
			if (slot >= floatStart)
				out[slot] = sign;
			else
				out[floatStart] = sign;
		}
		if (allSuppressed) {
			for (int i = 0; i < n; i++)
				if (sym[i] != '9')
					out[i] = fill;
		}
		StringBuilder result = new StringBuilder();
		for (char ch : out)
			if (ch != 0)
				result.append(ch);
		if (!tail.isEmpty())
			result.append(negative ? tail : "  ");
		return result.toString();
	}

	private static boolean hasNineAfter(char[] sym, int from) {
		for (int i = from + 1; i < sym.length; i++)
			if (sym[i] == '9')
				return true;
		return false;
	}
}
