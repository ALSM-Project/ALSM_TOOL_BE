package com.res.cobol;

import static org.junit.jupiter.api.Assertions.assertTrue;

import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.Path;

import org.junit.jupiter.api.Test;
import org.junit.jupiter.api.io.TempDir;

/** Statements before the first paragraph, and numeric DISPLAY items that hold typed characters. */
class LeadingStatementsTest {

	@TempDir
	Path temp;

	private String tasklet(String id, String... lines) throws Exception {
		Path project = temp.resolve("p-" + id);
		Files.createDirectories(project);
		Files.write(project.resolve(id.toLowerCase() + ".cbl"), (String.join("\n", lines) + "\n").getBytes(StandardCharsets.UTF_8));
		ConverterRun.convert(project, temp);
		return GeneratedJava.read(temp, id.substring(0, 1) + id.substring(1).toLowerCase() + "Tasklet.java");
	}

	@Test
	void statementsBeforeTheFirstParagraphFallIntoIt() throws Exception {
		String java = tasklet("LEADSTMT",
				"       IDENTIFICATION DIVISION.",
				"       PROGRAM-ID. LEADSTMT.",
				"       DATA DIVISION.",
				"       WORKING-STORAGE SECTION.",
				"       01  WS-A  PIC 9(4) VALUE 0.",
				"       PROCEDURE DIVISION.",
				"           MOVE 5 TO WS-A.",
				"       0000-START.",
				"           ADD 1 TO WS-A.",
				"       0100-NEXT.",
				"           ADD 2 TO WS-A.",
				"           GOBACK.");
		assertTrue(java.contains("perform__(P____0000Start, P____0100Next);"), java);
	}

	@Test
	void aNumericDisplayItemComparedWithSpacesOrAStarIsItsStoredText() throws Exception {
		String java = tasklet("SCREENIN",
				"       IDENTIFICATION DIVISION.",
				"       PROGRAM-ID. SCREENIN.",
				"       DATA DIVISION.",
				"       WORKING-STORAGE SECTION.",
				"       01  MAPI.",
				"           05  ACCTI  PIC 9(11).",
				"       01  WS-ID     PIC X(11).",
				"       PROCEDURE DIVISION.",
				"           IF ACCTI = '*' OR ACCTI = SPACES",
				"               MOVE LOW-VALUES TO WS-ID",
				"           ELSE",
				"               MOVE ACCTI TO WS-ID",
				"           END-IF.",
				"           GOBACK.");
		assertTrue(java.contains("Compare.eq(model.getMapi().getAcctiRaw(),\"*\")"), java);
		assertTrue(java.contains("Compare.spaces(model.getMapi().getAcctiRaw())==0"), java);
		assertTrue(java.contains(".format(model.getMapi().getAcctiRaw())"), java);
	}

	@Test
	void jobParmDoesNotOverwriteTheArgumentsOfACalledProgram() throws Exception {
		String java = tasklet("PARMSUB",
				"       IDENTIFICATION DIVISION.",
				"       PROGRAM-ID. PARMSUB.",
				"       DATA DIVISION.",
				"       LINKAGE SECTION.",
				"       01 REC PIC X(100).",
				"       PROCEDURE DIVISION USING REC.",
				"           GOBACK.");
		assertTrue(java.contains("if (!calledBySubprogram__ && jobParameters != null && jobParameters.get(\"PARM\") != null)"), java);
		assertTrue(java.contains("calledBySubprogram__ = true;"), java);
	}

	@Test
	void dfhcommareaIsLoadedFromTheIncomingCommarea() throws Exception {
		String java = tasklet("COMMIN",
				"       IDENTIFICATION DIVISION.",
				"       PROGRAM-ID. COMMIN.",
				"       DATA DIVISION.",
				"       WORKING-STORAGE SECTION.",
				"       01  WS-KEEP  PIC X(10).",
				"       LINKAGE SECTION.",
				"       01  DFHCOMMAREA  PIC X(100).",
				"       PROCEDURE DIVISION.",
				"           IF EIBCALEN = 0",
				"               MOVE SPACES TO WS-KEEP",
				"           ELSE",
				"               MOVE DFHCOMMAREA(1:EIBCALEN) TO WS-KEEP",
				"           END-IF.",
				"           EXEC CICS RETURN END-EXEC.");
		assertTrue(java.contains("getIncomingCommarea()"), java);
		assertTrue(java.indexOf("getEibcalen()") < java.indexOf("getIncomingCommarea()"), java);
	}
}
