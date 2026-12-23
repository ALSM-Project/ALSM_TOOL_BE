package jp.co.alsm.common;

import java.util.ArrayList;
import java.util.List;

/**
 * The SIZE ERROR condition of ADD / SUBTRACT / MULTIPLY / DIVIDE / COMPUTE with an ON SIZE ERROR (or NOT ON SIZE ERROR)
 * phrase. While such a statement runs, a store whose value does not fit the receiving picture does not change the item
 * and marks the statement; the statement then takes its ON SIZE ERROR branch. Without the phrase nothing is tracked
 * and the high-order digits are dropped, as COBOL does.
 */
public final class SizeError {

	private static final ThreadLocal<List<boolean[]>> FRAMES = ThreadLocal.withInitial(ArrayList::new);

	private SizeError() {
	}

	/** Opens a statement; returns the depth to hand back to {@link #end(int)}. */
	public static int begin() {
		List<boolean[]> frames = FRAMES.get();
		frames.add(new boolean[1]);
		return frames.size() - 1;
	}

	/** Closes the statement opened at {@code depth} (and anything left open inside it); true when it had a size error. */
	public static boolean end(int depth) {
		List<boolean[]> frames = FRAMES.get();
		boolean error = false;
		while (frames.size() > depth) {
			error |= frames.remove(frames.size() - 1)[0];
		}
		return error;
	}

	/** True inside a statement that has an ON SIZE ERROR / NOT ON SIZE ERROR phrase. */
	public static boolean active() {
		return !FRAMES.get().isEmpty();
	}

	/** Marks the running statement as having a size error. */
	public static void flag() {
		List<boolean[]> frames = FRAMES.get();
		if (!frames.isEmpty()) {
			frames.get(frames.size() - 1)[0] = true;
		}
	}
}
