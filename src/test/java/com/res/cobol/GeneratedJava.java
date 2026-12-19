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
				"helper/InvalidFormatException.java" })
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
				"	public static double asDouble(Object v) { return asBigDecimal(v).doubleValue(); }", "}", "")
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
