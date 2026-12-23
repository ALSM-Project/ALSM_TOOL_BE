package com.res.cobol;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertTrue;

import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.Path;

import org.junit.jupiter.api.Test;
import org.junit.jupiter.api.io.TempDir;

/** How a program starts and ends: it falls through its paragraphs, GOBACK ends it, a failed READ sets the status. */
class ProgramEntryFlowTest {

	@TempDir
	Path temp;

	private String tasklet(String id, String data, String... procedure) throws Exception {
		Path project = temp.resolve("project-" + id);
		Files.createDirectories(project);
		String head = String.join("\n",
				"       IDENTIFICATION DIVISION.",
				"       PROGRAM-ID. " + id + ".",
				"       ENVIRONMENT DIVISION.",
				"       INPUT-OUTPUT SECTION.",
				"       FILE-CONTROL.",
				"           SELECT IN-FILE ASSIGN TO INFILE",
				"               ORGANIZATION IS SEQUENTIAL",
				"               FILE STATUS IS IN-STATUS.",
				"       DATA DIVISION.",
				"       FILE SECTION.",
				"       FD  IN-FILE.",
				"       01  IN-REC  PIC X(10).",
				"       WORKING-STORAGE SECTION.",
				"       01  IN-STATUS PIC XX.",
				"       01  WS-A   PIC 9(3) VALUE 0.",
				data,
				"       PROCEDURE DIVISION.") + "\n";
		Files.write(project.resolve(id.toLowerCase() + ".cbl"),
				(head + String.join("\n", procedure) + "\n").getBytes(StandardCharsets.UTF_8));
		ConverterRun.convert(project, temp);
		return GeneratedJava.read(temp, Character.toUpperCase(id.charAt(0)) + id.substring(1).toLowerCase() + "Tasklet.java");
	}

	@Test
	void theFirstParagraphFallsThroughToTheNextOnes() throws Exception {
		String java = tasklet("FALLTHRU", "",
				"       MAIN-PROC.",
				"           MOVE 1 TO WS-A.",
				"       NEXT-PROC.",
				"           ADD 1 TO WS-A.",
				"           STOP RUN.");
		assertTrue(java.contains("perform__(P__mainProc, P__nextProc);"), java);
	}

	@Test
	void gobackAndExitProgramEndTheProgram() throws Exception {
		String java = tasklet("ENDS", "",
				"       MAIN-PROC.",
				"           IF WS-A = 0",
				"              GOBACK",
				"           END-IF.",
				"           DISPLAY 'NOT HERE'.",
				"       OTHER-PROC.",
				"           DISPLAY 'OTHER'.");
		int stops = java.split("throw new CobolSupport\\.StopRun\\(\\)", -1).length - 1;
		assertTrue(stops >= 1, java);
		assertTrue(java.contains("GOBACK") || stops >= 1, java);
	}

	@Test
	void aSingleParagraphProgramStillCallsItDirectly() throws Exception {
		String java = tasklet("SINGLE", "",
				"       MAIN-PROC.",
				"           DISPLAY 'HI'.",
				"           STOP RUN.");
		assertFalse(java.contains("perform__(P__mainProc"), java);
	}

	@Test
	void aFailedReadSetsTheFileStatusToo() throws Exception {
		String java = tasklet("READERR", "",
				"       MAIN-PROC.",
				"           OPEN INPUT IN-FILE.",
				"           READ IN-FILE.",
				"           IF IN-STATUS NOT = '00'",
				"              DISPLAY 'FAIL'",
				"           END-IF.",
				"           STOP RUN.");
		int at = java.indexOf("catch(java.io.IOException ioe)", java.indexOf("readRecord"));
		assertTrue(at > 0, java);
		String handler = java.substring(at, Math.min(java.length(), at + 160));
		assertTrue(handler.contains("setInStatus(inFile.getFileStatus())"), handler);
		assertEquals(-1, handler.indexOf("RuntimeException"), handler);
	}
}
