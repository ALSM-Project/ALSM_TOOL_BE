package com.res.cobol;

import static org.junit.jupiter.api.Assertions.assertTrue;

import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.Path;

import org.junit.jupiter.api.Test;
import org.junit.jupiter.api.io.TempDir;

/** An unsigned DISPLAY numeric item is its stored digits for IS NUMERIC and for a CICS key. */
class NumericTextTest {

	@TempDir
	Path temp;

	@Test
	void isNumericAndRidfldReadTheStoredDigits() throws Exception {
		Path project = temp.resolve("project");
		Files.createDirectories(project);
		String source = String.join("\n",
				"       IDENTIFICATION DIVISION.",
				"       PROGRAM-ID. NUMTEXT.",
				"       DATA DIVISION.",
				"       WORKING-STORAGE SECTION.",
				"       01  WS-VARS.",
				"           05  WS-OPTION    PIC 9(02).",
				"           05  ACCT-ID      PIC 9(11).",
				"       01  ACCT-REC         PIC X(40).",
				"       PROCEDURE DIVISION.",
				"       MAIN-PARA.",
				"           IF WS-OPTION IS NOT NUMERIC",
				"               MOVE ZERO TO WS-OPTION",
				"           END-IF",
				"           EXEC CICS READ FILE('ACCTDAT') INTO(ACCT-REC)",
				"                RIDFLD(ACCT-ID) END-EXEC",
				"           EXEC CICS RETURN END-EXEC.",
				"");
		Files.write(project.resolve("numtext.cbl"), source.getBytes(StandardCharsets.UTF_8));
		ConverterRun.convert(project, temp);
		String java = GeneratedJava.read(temp, "NumtextTasklet.java");
		assertTrue(java.contains("Compare.isNumeric(model.getWsVars().getWsOptionRaw())"), java);
		assertTrue(java.contains("getAcctIdRaw()"), java);
	}

	@Test
	void valueQuoteIsOneDoubleQuoteCharacter() throws Exception {
		Path project = temp.resolve("quote");
		Files.createDirectories(project);
		String source = String.join("\n",
				"       IDENTIFICATION DIVISION.",
				"       PROGRAM-ID. QUOTEV.",
				"       DATA DIVISION.",
				"       WORKING-STORAGE SECTION.",
				"       01  KEYS.",
				"           02  DFHENTER  PIC X VALUE QUOTE.",
				"           02  DFHTRIG   PIC X VALUE '\"'.",
				"       PROCEDURE DIVISION.",
				"           DISPLAY DFHENTER DFHTRIG.",
				"           GOBACK.",
				"");
		Files.write(project.resolve("quotev.cbl"), source.getBytes(StandardCharsets.UTF_8));
		ConverterRun.convert(project, temp);
		String java = GeneratedJava.read(temp, "QuotevModel.java");
		assertTrue(java.contains("setDfhenter(\"\\\"\")"), java);
		assertTrue(java.contains("setDfhtrig(\"\\\"\")"), java);
	}
}
