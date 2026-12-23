package com.res.cobol;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertTrue;

import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.Path;
import java.util.List;

import org.junit.jupiter.api.Test;
import org.junit.jupiter.api.io.TempDir;

import com.jayway.jsonpath.DocumentContext;

/**
 * USAGE COMP / COMP-3 written on an 01 group (CBSTM03A: 01 COMP3-VARIABLES COMP-3.). The group was
 * not taken for data (the usage codes 20 and 30 lie above POINTER), so it was missing from the
 * Model while the Tasklet calls model.getComp3Variables(); the backend patched one program's
 * Model by name. INITIALIZE skipped COMP / COMP-3 items for the same reason, and the group's items
 * were laid out as DISPLAY numbers.
 */
class GroupUsageTest {

	@TempDir
	Path temp;

	private static final String PROGRAM = String.join("\n",
			"       IDENTIFICATION DIVISION.",
			"       PROGRAM-ID. GRPUSE4.",
			"       DATA DIVISION.",
			"       WORKING-STORAGE SECTION.",
			"       01  COMP-VARIABLES          COMP.",
			"           05  CR-CNT              PIC S9(4) VALUE 0.",
			"           05  TR-CNT              PIC S9(4) VALUE 0.",
			"       01  COMP3-VARIABLES         COMP-3.",
			"           05  WS-TOTAL-AMT        PIC S9(9)V99 VALUE 0.",
			"       01  WS-TRN-AMT              PIC S9(9)V99.",
			"       01  TRNX-AMT                PIC S9(9)V99 VALUE 12.50.",
			"       PROCEDURE DIVISION.",
			"           MOVE ZERO TO WS-TOTAL-AMT.",
			"           ADD TRNX-AMT TO WS-TOTAL-AMT.",
			"           ADD 1 TO CR-CNT.",
			"           MOVE WS-TOTAL-AMT TO WS-TRN-AMT.",
			"           INITIALIZE COMP3-VARIABLES.",
			"           DISPLAY WS-TRN-AMT ' ' CR-CNT.",
			"           STOP RUN.",
			"");

	private static final String CHECKS = String.join("\n",
			"	public java.util.List<String> check() {",
			"		java.util.List<String> failed = new java.util.ArrayList<>();",
			"		if (model.getComp3Variables().getWsTotalAmt().signum() != 0) failed.add(\"total starts at 0\");",
			"		if (model.getCompVariables().getCrCnt() != 0) failed.add(\"count starts at 0\");",
			"		model.getComp3Variables().setWsTotalAmt(new java.math.BigDecimal(\"12.50\"));",
			"		if (model.getComp3Variables().getWsTotalAmt().compareTo(new java.math.BigDecimal(\"12.50\")) != 0)",
			"			failed.add(\"total \" + model.getComp3Variables().getWsTotalAmt());",
			"		model.getCompVariables().setCrCnt(1 + model.getCompVariables().getCrCnt());",
			"		if (model.getCompVariables().getCrCnt() != 1) failed.add(\"count \" + model.getCompVariables().getCrCnt());",
			"		return failed;",
			"	}");

	@Test
	void groupLevelCompAndComp3AreInTheModel() throws Exception {
		Path project = temp.resolve("project");
		Files.createDirectories(project);
		Files.write(project.resolve("grpuse4.cob"), PROGRAM.getBytes(StandardCharsets.US_ASCII));
		DocumentContext report = ConverterRun.convert(project, temp);
		assertEquals(Integer.valueOf(1), report.read("$.converted", Integer.class),
				String.valueOf((Object) report.read("$.failures", Object.class)));

		String model = GeneratedJava.read(temp, "Grpuse4Model.java");
		String tasklet = GeneratedJava.read(temp, "Grpuse4Tasklet.java");
		assertFalse(model.contains("The translator only writes a Model"), "fallback Model written:\n" + model);
		assertTrue(model.contains("private CompVariables compVariables;"), model);
		assertTrue(model.contains("private Comp3Variables comp3Variables;"), model);
		// The children take the group's USAGE: laid out like an item that says COMP / COMP-3 itself, in COBOL's
		// own bytes (S9(4) COMP is 2, S9(9)V99 COMP-3 is 6).
		assertTrue(model.contains("crCnt = record.subSequence(0,2).withFormat(\"S9(4)\").withOption(\"COMP\");"), model);
		assertTrue(model.contains("trCnt = record.subSequence(2,4).withFormat(\"S9(4)\").withOption(\"COMP\");"), model);
		assertTrue(model.contains("wsTotalAmt = record.subSequence(0,6).withFormat(\"S9(9)V99\").withOption(\"COMP-3\");"),
				model);
		// INITIALIZE COMP3-VARIABLES zeroes its packed item (it used to be left as it was).
		int initialize = tasklet.indexOf("model.setWsTrnAmt(");
		assertTrue(initialize > 0 && tasklet.indexOf("getComp3Variables().setWsTotalAmt(", initialize) > 0,
				"INITIALIZE left WS-TOTAL-AMT alone:\n" + tasklet);

		List<String> failed = GeneratedJava.run(temp, model, "Grpuse4", CHECKS);
		assertTrue(failed.isEmpty(), failed.toString());
	}
}
