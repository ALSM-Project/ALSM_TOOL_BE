package com.res.cobol;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertTrue;

import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.Path;
import java.util.Arrays;
import java.util.List;
import java.util.Locale;
import java.util.regex.Matcher;
import java.util.regex.Pattern;

import org.junit.jupiter.api.Test;
import org.junit.jupiter.api.io.TempDir;

import com.jayway.jsonpath.DocumentContext;

/**
 * Condition-names (88) under an OCCURS item, used with subscripts: SELECT-OK(I). The Tasklet calls
 * a boolean getter taking the subscripts; it used to be missing (the Model got String accessors
 * named after the condition instead), so the program did not compile unless the backend patched
 * the getters in for one program name (COCRDLIC). Whatever the program is called, the getters
 * must be generated, compile, and test the right element, LOW-VALUES and SPACES included.
 */
class Level88OccursTest {

	@TempDir
	Path temp;

	private static String program(String programId) {
		return String.join("\n",
				"       IDENTIFICATION DIVISION.",
				"       PROGRAM-ID. " + programId + ".",
				"       DATA DIVISION.",
				"       WORKING-STORAGE SECTION.",
				"       01  WS-FLAGS.",
				"           05 WS-SEL-FLAGS          PIC X(3) VALUE LOW-VALUES.",
				"           05 WS-SEL-ARRAY REDEFINES WS-SEL-FLAGS.",
				"              10 WS-SEL             PIC X(1) OCCURS 3 TIMES.",
				"                 88 SEL-OK          VALUES 'S', 'U'.",
				"                 88 SEL-VIEW        VALUE 'S'.",
				"                 88 SEL-BLANK       VALUES ' ',",
				"                                    LOW-VALUES.",
				"                 88 SEL-HIGH        VALUE HIGH-VALUES.",
				"                 88 SEL-RANGE       VALUE 'A' THRU 'C'.",
				"       01  WS-GRID.",
				"           05 WS-ROW OCCURS 2 TIMES.",
				"              10 WS-CELL OCCURS 3 TIMES.",
				"                 15 WS-CELL-CODE    PIC X(2).",
				"                    88 CELL-EMPTY   VALUES SPACES, LOW-VALUES.",
				"                    88 CELL-AB      VALUES 'AA', 'BB'.",
				"              10 WS-ROW-NUM         PIC 9(2).",
				"                 88 ROW-SMALL       VALUE 1 THRU 5.",
				"       01  WS-ERRS.",
				"           05 WS-ERR OCCURS 3 TIMES.",
				"              10 WS-ERR-FLAG        PIC X.",
				"                 88 ERR-ON          VALUE '1'.",
				"       01  WS-PLAIN.",
				"           05 WS-PLAIN-FLAG         PIC X VALUE LOW-VALUES.",
				"              88 PLAIN-BLANK        VALUES ' ', LOW-VALUES.",
				"       77  I                        PIC 9 VALUE 1.",
				"       77  J                        PIC 9 VALUE 1.",
				"       PROCEDURE DIVISION.",
				"           IF SEL-OK(I) DISPLAY 'OK' END-IF.",
				"           IF SEL-VIEW(I) DISPLAY 'VIEW' END-IF.",
				"           IF SEL-BLANK(I) DISPLAY 'BLANK' END-IF.",
				"           IF SEL-HIGH(I) DISPLAY 'HIGH' END-IF.",
				"           IF SEL-RANGE(I) DISPLAY 'RANGE' END-IF.",
				"           IF CELL-EMPTY(I, J) DISPLAY 'EMPTY' END-IF.",
				"           IF CELL-AB(I J) DISPLAY 'AB' END-IF.",
				"           IF ROW-SMALL(I) DISPLAY 'SMALL' END-IF.",
				"           SET ERR-ON(I) TO TRUE.",
				"           IF ERR-ON(I) DISPLAY 'ERR' END-IF.",
				"           SET SEL-VIEW(2) TO TRUE.",
				"           IF PLAIN-BLANK DISPLAY 'PLAIN' END-IF.",
				"           STOP RUN.",
				"");
	}

	/** Checks run against the generated Model through the generated condition getters. */
	private static final String CHECKS = String.join("\n",
			"	public java.util.List<String> check() {",
			"		java.util.List<String> failed = new java.util.ArrayList<>();",
			"		// VALUE LOW-VALUES: every element starts out blank (x'00'), none selected.",
			"		for (int i = 0; i < 3; i++) {",
			"			expect(failed, \"blank \" + i, getSelBlank(i), true);",
			"			expect(failed, \"ok \" + i, getSelOk(i), false);",
			"		}",
			"		expect(failed, \"plain blank\", getPlainBlank(), true);",
			"		model.getWsFlags().setWsSel(1, \"S\");",
			"		expect(failed, \"ok 1 after S\", getSelOk(1), true);",
			"		expect(failed, \"view 1 after S\", getSelView(1), true);",
			"		expect(failed, \"blank 1 after S\", getSelBlank(1), false);",
			"		expect(failed, \"ok 0 untouched\", getSelOk(0), false);",
			"		expect(failed, \"ok 2 untouched\", getSelOk(2), false);",
			"		model.getWsFlags().setWsSel(2, \"U\");",
			"		expect(failed, \"ok 2 after U\", getSelOk(2), true);",
			"		expect(failed, \"view 2 after U\", getSelView(2), false);",
			"		model.getWsFlags().setWsSel(0, \" \");",
			"		expect(failed, \"blank 0 after space\", getSelBlank(0), true);",
			"		model.getWsFlags().setWsSel(0, \"B\");",
			"		expect(failed, \"range 0 B\", getSelRange(0), true);",
			"		expect(failed, \"blank 0 after B\", getSelBlank(0), false);",
			"		model.getWsFlags().setWsSel(0, \"D\");",
			"		expect(failed, \"range 0 D\", getSelRange(0), false);",
			"		model.getWsFlags().setWsSel(0, CobolFunction.highValues());",
			"		expect(failed, \"high 0\", getSelHigh(0), true);",
			"		expect(failed, \"high 1\", getSelHigh(1), false);",
			"		// Two subscripts: row, then cell.",
			"		for (int r = 0; r < 2; r++) for (int c = 0; c < 3; c++) model.getWsGrid().setWsCellCode(r, c, \"XX\");",
			"		model.getWsGrid().setWsCellCode(1, 2, \"AA\");",
			"		expect(failed, \"ab 1,2\", getCellAb(1, 2), true);",
			"		expect(failed, \"ab 0,2\", getCellAb(0, 2), false);",
			"		expect(failed, \"ab 1,1\", getCellAb(1, 1), false);",
			"		model.getWsGrid().setWsCellCode(0, 1, \"BB\");",
			"		expect(failed, \"ab 0,1\", getCellAb(0, 1), true);",
			"		model.getWsGrid().setWsCellCode(1, 1, CobolFunction.lowValues());",
			"		expect(failed, \"empty 1,1 low-values\", getCellEmpty(1, 1), true);",
			"		model.getWsGrid().setWsCellCode(0, 0, \"  \");",
			"		expect(failed, \"empty 0,0 spaces\", getCellEmpty(0, 0), true);",
			"		expect(failed, \"empty 0,2\", getCellEmpty(0, 2), false);",
			"		expect(failed, \"empty 1,2\", getCellEmpty(1, 2), false);",
			"		model.getWsGrid().setWsRowNum(1, 3);",
			"		model.getWsGrid().setWsRowNum(0, 9);",
			"		expect(failed, \"small 1\", getRowSmall(1), true);",
			"		expect(failed, \"small 0\", getRowSmall(0), false);",
			"		model.getWsErrs().setWsErrFlag(2, \"1\");",
			"		expect(failed, \"err 2\", getErrOn(2), true);",
			"		expect(failed, \"err 0\", getErrOn(0), false);",
			"		return failed;",
			"	}",
			"",
			"	private static void expect(java.util.List<String> failed, String what, boolean actual, boolean expected) {",
			"		if (actual != expected) failed.add(what + \": expected \" + expected);",
			"	}");

	private static final Pattern CONDITION_GETTER = Pattern
			.compile("(?m)^\\tpublic boolean get\\w+\\([^)]*\\) \\{\\R\\t\\treturn [^\\n]*;\\R\\t\\}");

	@Test
	void conditionsUnderOccursCompileAndTestTheSubscriptedElementWhateverTheProgramIsCalled() throws Exception {
		for (String programId : Arrays.asList("ANYNAME7", "COCRDLIX")) {
			Path work = temp.resolve(programId.toLowerCase(Locale.ROOT));
			Path project = work.resolve("project");
			Files.createDirectories(project);
			Files.write(project.resolve(programId.toLowerCase(Locale.ROOT) + ".cob"),
					program(programId).getBytes(StandardCharsets.US_ASCII));
			DocumentContext report = ConverterRun.convert(project, work);
			assertEquals(Integer.valueOf(1), report.read("$.converted", Integer.class),
					String.valueOf((Object) report.read("$.failures", Object.class)));

			String className = programId.substring(0, 1) + programId.substring(1).toLowerCase(Locale.ROOT);
			String tasklet = GeneratedJava.read(work, className + "Tasklet.java");
			String model = GeneratedJava.read(work, className + "Model.java");

			// One boolean getter per condition, taking one index per enclosing table.
			assertTrue(tasklet.contains("public boolean getSelOk(int idx1) {"), tasklet);
			assertTrue(tasklet.contains("return Compare.eq(model.getWsFlags().getWsSel(idx1),\"S\") || "
					+ "Compare.eq(model.getWsFlags().getWsSel(idx1),\"U\");"), tasklet);
			assertTrue(tasklet.contains("public boolean getCellEmpty(int idx1,int idx2) {"), tasklet);
			assertTrue(tasklet.contains("getWsCellCode(idx1,idx2),CobolFunction.lowValues())"), tasklet);
			assertTrue(tasklet.contains("public boolean getRowSmall(int idx1) {"), tasklet);
			assertTrue(tasklet.contains("public boolean getErrOn(int idx1) {"), tasklet);
			// LOW-VALUES is x'00', not the number Integer.MIN_VALUE.
			assertFalse(tasklet.contains("2147483648"), tasklet);
			assertFalse(model.contains("2147483648"), model);
			// SET cond(I) TO TRUE writes that element, not the whole table.
			assertTrue(tasklet.contains("model.getWsErrs().setWsErrFlag((model.getI()) - 1,\"1\");"), tasklet);
			assertTrue(tasklet.contains("model.getWsFlags().setWsSel(1,\"S\");"), tasklet);
			// The condition is not an item of the Model.
			assertFalse(model.contains("getSelOk("), model);
			assertFalse(model.contains("getErrOn("), model);
			assertFalse(model.contains("getCellEmpty("), model);

			List<String> failed = runChecks(work, model, tasklet, className);
			assertTrue(failed.isEmpty(), programId + ": " + failed);
		}
	}

	/** The Tasklet's condition getters exactly as generated, then CHECKS, run against the Model. */
	private static List<String> runChecks(Path work, String model, String tasklet, String className)
			throws Exception {
		StringBuilder getters = new StringBuilder();
		Matcher m = CONDITION_GETTER.matcher(tasklet);
		while (m.find())
			getters.append(m.group()).append("\n\n");
		return GeneratedJava.run(work, model, className, getters + CHECKS);
	}
}
