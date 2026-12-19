package com.res.cobol;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertTrue;

import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.Path;
import java.util.List;
import java.util.regex.Matcher;
import java.util.regex.Pattern;

import org.junit.jupiter.api.Test;
import org.junit.jupiter.api.io.TempDir;

import com.jayway.jsonpath.DocumentContext;

/**
 * A program whose WORKING-STORAGE holds only elementary items (LOADACCT): its FILE SECTION records
 * belong in the Model too. They used to be left out - the Model was only written when a
 * WORKING-STORAGE group started the walk - so model.getIdxRec() / setRawRec() did not compile,
 * and the backend added them by hand for that one program name. Reference modification of a PIC X
 * item, RAW-REC(12:289), reads those characters; it used to read the whole item.
 */
class FileRecordModelTest {

	@TempDir
	Path temp;

	private static final String PROGRAM = String.join("\n",
			"       IDENTIFICATION DIVISION.",
			"       PROGRAM-ID. FDONLY9.",
			"       ENVIRONMENT DIVISION.",
			"       INPUT-OUTPUT SECTION.",
			"       FILE-CONTROL.",
			"           SELECT RAW-FILE ASSIGN TO RAWFILE",
			"                  ORGANIZATION IS LINE SEQUENTIAL",
			"                  FILE STATUS IS RAW-STATUS.",
			"           SELECT IDX-FILE ASSIGN TO IDXFILE",
			"                  ORGANIZATION IS INDEXED",
			"                  ACCESS MODE IS DYNAMIC",
			"                  RECORD KEY IS FD-ACCT-ID",
			"                  FILE STATUS IS IDX-STATUS.",
			"       DATA DIVISION.",
			"       FILE SECTION.",
			"       FD  RAW-FILE.",
			"       01  RAW-REC PIC X(30).",
			"       FD  IDX-FILE.",
			"       01  IDX-REC.",
			"           05 FD-ACCT-ID   PIC 9(11).",
			"           05 FD-ACCT-DATA PIC X(19).",
			"       WORKING-STORAGE SECTION.",
			"       01  RAW-STATUS PIC XX.",
			"       01  IDX-STATUS PIC XX.",
			"       01  WS-COUNT   PIC 9(5) VALUE 0.",
			"       PROCEDURE DIVISION.",
			"       MAIN-PROC.",
			"           OPEN INPUT RAW-FILE.",
			"           OPEN OUTPUT IDX-FILE.",
			"           READ RAW-FILE",
			"               AT END GO TO CLOSE-FILES",
			"           END-READ.",
			"           MOVE RAW-REC(1:11) TO FD-ACCT-ID",
			"           MOVE RAW-REC(12:19) TO FD-ACCT-DATA",
			"           WRITE IDX-REC",
			"               INVALID KEY",
			"                   DISPLAY 'DUPLICATE KEY: ' FD-ACCT-ID",
			"           END-WRITE.",
			"           ADD 1 TO WS-COUNT.",
			"       CLOSE-FILES.",
			"           CLOSE RAW-FILE.",
			"           CLOSE IDX-FILE.",
			"           STOP RUN.",
			"");

	/** The two MOVE statements as generated, run on a record read from the file. */
	private static final String CHECKS = String.join("\n",
			"	public java.util.List<String> check() {",
			"		java.util.List<String> failed = new java.util.ArrayList<>();",
			"		model.setRawRec(\"00000000042HELLO WORLD        \");",
			"		%MOVES%",
			"		if (model.getIdxRec().getFdAcctId() != 42L) failed.add(\"id \" + model.getIdxRec().getFdAcctId());",
			"		if (!\"HELLO WORLD        \".equals(model.getIdxRec().getFdAcctData()))",
			"			failed.add(\"data [\" + model.getIdxRec().getFdAcctData() + \"]\");",
			"		if (!\"00000000042HELLO WORLD        \".equals(model.getIdxRec().toString()))",
			"			failed.add(\"record [\" + model.getIdxRec() + \"]\");",
			"		// A short record (a line-sequential line without its trailing spaces) reads as padded.",
			"		model.setRawRec(\"00000000007AB\");",
			"		%MOVES%",
			"		if (model.getIdxRec().getFdAcctId() != 7L) failed.add(\"short id \" + model.getIdxRec().getFdAcctId());",
			"		if (!\"AB                 \".equals(model.getIdxRec().getFdAcctData()))",
			"			failed.add(\"short data [\" + model.getIdxRec().getFdAcctData() + \"]\");",
			"		return failed;",
			"	}");

	@Test
	void fileRecordsOfAProgramWithoutWorkingStorageGroupsAreInTheModelAndRefModReadsThoseCharacters()
			throws Exception {
		Path project = temp.resolve("project");
		Files.createDirectories(project);
		Files.write(project.resolve("fdonly9.cbl"), PROGRAM.getBytes(StandardCharsets.US_ASCII));
		DocumentContext report = ConverterRun.convert(project, temp);
		assertEquals(Integer.valueOf(1), report.read("$.converted", Integer.class),
				String.valueOf((Object) report.read("$.failures", Object.class)));

		String model = GeneratedJava.read(temp, "Fdonly9Model.java");
		String tasklet = GeneratedJava.read(temp, "Fdonly9Tasklet.java");
		assertFalse(model.contains("The translator only writes a Model"), "fallback Model written:\n" + model);
		assertTrue(model.contains("private IdxRec idxRec;"), model);
		assertTrue(model.contains("private String rawRec;"), model);
		assertTrue(model.contains("private String rawStatus;"), model);

		StringBuilder moves = new StringBuilder();
		Matcher m = Pattern.compile("(?m)^\\s*(model\\.getIdxRec\\(\\)\\.setFdAcct\\w+\\(.*\\);)\\s*$").matcher(tasklet);
		while (m.find())
			moves.append(m.group(1)).append("\n\t\t");
		assertTrue(moves.toString().contains(".substring("), "reference modification dropped:\n" + tasklet);

		List<String> failed = GeneratedJava.run(temp, model, "Fdonly9",
				CHECKS.replace("%MOVES%", moves.toString()));
		assertTrue(failed.isEmpty(), failed.toString());
	}
}
