package com.res.cobol;

import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertTrue;

import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.Path;

import org.junit.jupiter.api.Test;
import org.junit.jupiter.api.io.TempDir;

/** A paragraph named X-EXIT that holds statements is a real paragraph; only a lone EXIT is a range marker. */
class ExitParagraphWithBodyTest {

	@TempDir
	Path temp;

	private String tasklet(String id, String... procedure) throws Exception {
		Path project = temp.resolve("project-" + id);
		Files.createDirectories(project);
		String head = String.join("\n",
				"       IDENTIFICATION DIVISION.",
				"       PROGRAM-ID. " + id + ".",
				"       DATA DIVISION.",
				"       WORKING-STORAGE SECTION.",
				"       01  WS-A   PIC 9(3) VALUE 0.",
				"       01  WS-DD  PIC X(8) VALUE SPACES.",
				"       PROCEDURE DIVISION.") + "\n";
		Files.write(project.resolve(id.toLowerCase() + ".cbl"),
				(head + String.join("\n", procedure) + "\n").getBytes(StandardCharsets.UTF_8));
		ConverterRun.convert(project, temp);
		return GeneratedJava.read(temp, Character.toUpperCase(id.charAt(0)) + id.substring(1).toLowerCase() + "Tasklet.java");
	}

	@Test
	void exitParagraphWithStatementsGetsAMethodAndARunnerCase() throws Exception {
		String java = tasklet("EXITBODY",
				"       0000-START.",
				"           PERFORM 8500-READ.",
				"           STOP RUN.",
				"       8500-READ.",
				"           IF WS-A = 0",
				"              GO TO 8599-EXIT",
				"           END-IF.",
				"           DISPLAY 'NOT HERE'.",
				"       8599-EXIT.",
				"           MOVE 'XREFFILE' TO WS-DD.",
				"           DISPLAY WS-DD.");
		assertTrue(java.contains("public void __8599Exit()"), java);
		assertTrue(java.contains("XREFFILE"), java);
	}

	@Test
	void aLoneExitParagraphStaysAMarker() throws Exception {
		String java = tasklet("EXITONLY",
				"       0000-START.",
				"           PERFORM 8500-READ THRU 8599-EXIT.",
				"           STOP RUN.",
				"       8500-READ.",
				"           DISPLAY 'READ'.",
				"       8599-EXIT.",
				"           EXIT.");
		assertFalse(java.contains("public void __8599Exit()"), java);
	}
}
