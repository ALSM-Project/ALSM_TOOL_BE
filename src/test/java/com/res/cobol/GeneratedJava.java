package com.res.cobol;

import static org.junit.jupiter.api.Assertions.assertTrue;

import java.io.StringWriter;
import java.lang.reflect.Method;
import java.net.URL;
import java.net.URLClassLoader;
import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.Path;
import java.nio.file.Paths;
import java.util.ArrayList;
import java.util.Arrays;
import java.util.List;
import java.util.regex.Matcher;
import java.util.regex.Pattern;
import java.util.stream.Stream;

import javax.tools.JavaCompiler;
import javax.tools.ToolProvider;

/**
 * Compiles a generated Model with the runtime it uses and a class Checks holding code taken from
 * the generated Tasklet (which itself needs Spring Batch), then runs Checks.check(): the generated
 * Java is checked by what it does, not by how it reads.
 */
final class GeneratedJava {

	private GeneratedJava() {
	}

	/** The text of a file the converter wrote under work/out. */
	static String read(Path work, String fileName) throws Exception {
		try (Stream<Path> files = Files.walk(work.resolve("out"))) {
			Path file = files.filter(f -> f.getFileName().toString().equals(fileName)).findFirst()
					.orElseThrow(() -> new AssertionError(fileName + " not generated"));
			return new String(Files.readAllBytes(file), StandardCharsets.UTF_8);
		}
	}

	/**
	 * @param body members of class Checks, in the Model's package, with a field model of the
	 *             Model already declared; it must declare List&lt;String&gt; check() returning
	 *             what failed
	 */
	@SuppressWarnings("unchecked")
	static List<String> run(Path work, String model, String className, String body) throws Exception {
		Matcher pkgMatch = Pattern.compile("(?m)^\\s*package\\s+([\\w.]+)\\s*;").matcher(model);
		assertTrue(pkgMatch.find(), "no package in\n" + model);
		String pkg = pkgMatch.group(1);
		Path src = work.resolve("check-src");
		Path pkgDir = src.resolve(pkg.replace('.', '/'));
		Files.createDirectories(pkgDir);
		Files.write(pkgDir.resolve(className + "Model.java"), model.getBytes(StandardCharsets.UTF_8));
		String checks = "package " + pkg + ";\n\nimport jp.co.alsm.helper.CobolFunction;\n"
				+ "import jp.co.alsm.helper.Compare;\nimport jp.co.alsm.helper.FieldFormat;\n\n"
				+ "public class Checks {\n\tpublic " + className + "Model model = new " + className + "Model();\n\n"
				+ body + "\n}\n";
		Files.write(pkgDir.resolve("Checks.java"), checks.getBytes(StandardCharsets.UTF_8));

		Path runtime = Paths.get("src", "main", "resources", "alsm-scaffold", "src", "main", "java", "jp", "co",
				"alsm");
		List<String> sources = new ArrayList<String>();
		for (String f : new String[] { "common/Record.java", "common/Constant.java", "helper/Compare.java",
				"helper/CobolFunction.java", "helper/FieldFormat.java", "helper/StringHelper.java",
				"helper/InvalidFormatException.java", "helper/NumericEdit.java", "common/SizeError.java",
				"helper/CobolString.java", "common/OverflowException.java" })
			sources.add(runtime.resolve(f).toAbsolutePath().toString());
		sources.add(pkgDir.resolve(className + "Model.java").toString());
		sources.add(pkgDir.resolve("Checks.java").toString());
		// The real CallSupport dispatches CALLs through Spring Batch, which is not on this classpath;
		// the Model only names its conversions (setX(Object)), which the checks never call.
		Path config = src.resolve("jp/co/alsm/config");
		Files.createDirectories(config);
		Files.write(config.resolve("CallSupport.java"), String.join("\n", "package jp.co.alsm.config;",
				"public final class CallSupport {",
				"	public static String asString(Object v) { return String.valueOf(v); }",
				"	public static java.math.BigDecimal asBigDecimal(Object v) { return new java.math.BigDecimal(asString(v).trim()); }",
				"	public static int asInt(Object v) { return asBigDecimal(v).intValue(); }",
				"	public static long asLong(Object v) { return asBigDecimal(v).longValue(); }",
				"	public static double asDouble(Object v) { return asBigDecimal(v).doubleValue(); }",
				"	public static String display(Object v, int intDigits, int scale, boolean signed) {",
				"		java.math.BigDecimal f = fit(asBigDecimal(v), intDigits, scale, signed);",
				"		StringBuilder t = new StringBuilder(f.unscaledValue().abs().toString());",
				"		while (t.length() < intDigits + scale) t.insert(0, '0');",
				"		if (scale > 0) t.insert(t.length() - scale, '.');",
				"		return (signed ? (f.signum() < 0 ? \"-\" : \"+\") : \"\") + t;",
				"	}",
				"	public static java.math.BigDecimal fit(java.math.BigDecimal v, int intDigits, int scale, boolean signed) {",
				"		java.math.BigInteger u = v.setScale(scale, java.math.RoundingMode.DOWN).unscaledValue();",
				"		java.math.BigInteger kept = u.abs().mod(java.math.BigInteger.TEN.pow(intDigits + scale));",
				"		return new java.math.BigDecimal(signed && u.signum() < 0 ? kept.negate() : kept, scale);",
				"	}",
				"	public static String displayNative(Object v, int scale, int bytes, boolean signed) { return String.valueOf(v); }",
				"	public static String splice(String t, Object v, int from, int to) { return t; }",
				"	public static String unsigned(String t) { return t; }",
				"	public static boolean available(String p) { return true; }",
				"	public static int returnCode() { return 0; }",
				"	public static void returnCode(int v) { }",
				"	public static String slice(Object v, int from, int to) { String t = v == null ? \"\" : v.toString(); int s = Math.max(from, 0); int e = to < 0 ? Math.max(t.length(), s) : Math.max(to, s); StringBuilder b = new StringBuilder(t); while (b.length() < e) b.append(' '); return b.substring(s, e); }",
				"	public static String alnum(String v, int n) { StringBuilder b = new StringBuilder(v == null ? \"\" : v); while (b.length() < n) b.append(' '); return b.substring(0, n); }",
				"	public static String overlay(String c, String r) { return r == null ? c : (c == null || c.length() <= r.length() ? r : r + c.substring(r.length())); }",
				"	public static java.math.BigDecimal fit(java.math.BigDecimal v, int intDigits, int scale, boolean signed, Object current) {",
				"		return fit(v, intDigits, scale, signed);",
				"	}", "}", "")
				.getBytes(StandardCharsets.UTF_8));
		sources.add(config.resolve("CallSupport.java").toString());

		Path classes = work.resolve("check-classes");
		Files.createDirectories(classes);
		JavaCompiler javac = ToolProvider.getSystemJavaCompiler();
		StringWriter errors = new StringWriter();
		List<String> options = new ArrayList<String>(Arrays.asList("-d", classes.toString(), "-cp",
				System.getProperty("java.class.path"), "-encoding", "UTF-8", "-nowarn"));
		boolean ok = javac.getTask(errors, null, null, options, null,
				javac.getStandardFileManager(null, null, StandardCharsets.UTF_8).getJavaFileObjectsFromStrings(sources))
				.call();
		assertTrue(ok, "generated code does not compile:\n" + errors + "\n" + checks);

		try (URLClassLoader loader = new URLClassLoader(new URL[] { classes.toUri().toURL() },
				GeneratedJava.class.getClassLoader())) {
			Class<?> type = loader.loadClass(pkg + ".Checks");
			Object instance = type.getConstructor().newInstance();
			Method check = type.getMethod("check");
			return (List<String>) check.invoke(instance);
		}
	}
}
