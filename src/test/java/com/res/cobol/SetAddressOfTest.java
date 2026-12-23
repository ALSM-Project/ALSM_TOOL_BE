package com.res.cobol;

import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertTrue;

import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.Path;

import org.junit.jupiter.api.Test;
import org.junit.jupiter.api.io.TempDir;

/** SET ADDRESS OF on a LINKAGE record: the item has no storage in Java and reads as low-values. */
class SetAddressOfTest {

	@TempDir
	Path temp;

	private String tasklet(String program, String source) throws Exception {
		Path project = temp.resolve("project");
		Files.createDirectories(project);
		Files.write(project.resolve(program + ".cbl"), source.getBytes(StandardCharsets.UTF_8));
		ConverterRun.convert(project, temp);
		return GeneratedJava.read(temp, program.substring(0, 1) + program.substring(1).toLowerCase() + "Tasklet.java");
	}

	@Test
	void aLinkageRecordPointedAtAControlBlockIsFilledWithLowValues() throws Exception {
		String java = tasklet("SETADDR", String.join("\n",
				"       IDENTIFICATION DIVISION.",
				"       PROGRAM-ID. SETADDR.",
				"       DATA DIVISION.",
				"       WORKING-STORAGE SECTION.",
				"       01  PSAPTR      POINTER.",
				"       01  WS-COUNT    PIC 9(4) VALUE 0.",
				"       LINKAGE SECTION.",
				"       01  TIOT-ENTRY.",
				"           05  TIO-LEN  PIC X(4).",
				"             88  END-OF-TIOT VALUE LOW-VALUES.",
				"       PROCEDURE DIVISION.",
				"           SET ADDRESS OF TIOT-ENTRY TO PSAPTR.",
				"           PERFORM UNTIL END-OF-TIOT",
				"               ADD 1 TO WS-COUNT",
				"           END-PERFORM.",
				"           GOBACK.",
				""));
		assertFalse(java.contains("UNSUPPORTED"), java);
		assertTrue(java.contains("getTiotEntry()") && java.contains("lowValues"), java);
	}
}
