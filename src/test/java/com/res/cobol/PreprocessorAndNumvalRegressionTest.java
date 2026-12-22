package com.res.cobol;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertTrue;

import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.Path;

import org.junit.jupiter.api.Test;
import org.junit.jupiter.api.io.TempDir;

import com.res.java.lib.CobolFunction;

/**
 * Regression tests for deterministic COBOL preprocessor / normalizer rules and
 * NUMVAL/TEST-NUMVAL semantic preservation.
 */
class PreprocessorAndNumvalRegressionTest {

	@TempDir
	Path temp;

	@Test
	void copyReplacingExpandsPartialWordParenthesizedPseudoTextAndOutOfOrderClauses() throws Exception {
		Path copyFile = temp.resolve("CSSETATY.cpy");
		Files.writeString(copyFile, String.join("\n",
				"           IF (FLG-(TESTVAR1)-NOT-OK",
				"           OR  FLG-(TESTVAR1)-BLANK)",
				"               MOVE DFHRED TO",
				"                    (SCRNVAR2)C OF (MAPNAME3)O",
				"           END-IF",
				""), StandardCharsets.UTF_8);

		Path mainFile = temp.resolve("TESTPROG.cbl");
		Files.writeString(mainFile, String.join("\n",
				"       IDENTIFICATION DIVISION.",
				"       PROGRAM-ID. TESTPROG.",
				"       PROCEDURE DIVISION.",
				"           COPY CSSETATY REPLACING",
				"             ==(MAPNAME3)== BY ==CACTUPA==",
				"             ==(SCRNVAR2)== BY ==ACSTTUS==",
				"             ==(TESTVAR1)== BY ==ACCT-STATUS== .",
				"           .",
				"           STOP RUN.",
				""), StandardCharsets.UTF_8);

		Path outFile = temp.resolve("TESTPROG.pp");
		Preprocessor pp = new Preprocessor();
		pp.setSourceFormat(Preprocessor.FORMAT_FIXED);
		pp.preprocess(mainFile.toString(), outFile.toString());

		String expanded = Files.readString(outFile, StandardCharsets.UTF_8);
		assertTrue(expanded.contains("FLG-ACCT-STATUS-NOT-OK"), "Expected partial-word replacement for TESTVAR1");
		assertTrue(expanded.contains("FLG-ACCT-STATUS-BLANK"), "Expected second partial-word replacement for TESTVAR1");
		assertTrue(expanded.contains("ACSTTUSC OF CACTUPAO"),
				"Expected out-of-order partial-word replacements for SCRNVAR2 and MAPNAME3");
		String activeCode = java.util.Arrays.stream(expanded.split("\r?\n"))
				.filter(l -> !l.startsWith("      *") && !l.startsWith("#"))
				.collect(java.util.stream.Collectors.joining("\n"));
		assertFalse(activeCode.contains("(TESTVAR1)"), "Unexpanded (TESTVAR1) remained in active code");
		assertFalse(activeCode.contains("(SCRNVAR2)"), "Unexpanded (SCRNVAR2) remained in active code");
		assertFalse(activeCode.contains("(MAPNAME3)"), "Unexpanded (MAPNAME3) remained in active code");
	}

	@Test
	void cicsNormalizerPreservesPeriodAfterCopyDirectiveAndRewritesNonTerminalExit() {
		String cobol = String.join("\n",
				"       IDENTIFICATION DIVISION.",
				"       PROGRAM-ID. P1.",
				"       PROCEDURE DIVISION.",
				"       EDIT-DATE-LE-EXIT.",
				"           EXIT",
				"           .",
				"           SET WS-EDIT-DATE-IS-VALID TO TRUE.",
				"       EDIT-DATE-CCYYMMDD-EXIT.",
				"           EXIT.",
				"       AFTER-EXIT-PARA.",
				"           COPY CSSETATY REPLACING",
				"             ==(TESTVAR1)== BY ==A== .",
				"           .",
				"       NEXT-PARA.",
				"           STOP RUN.",
				"");
		CicsNormalizer.Result result = CicsNormalizer.normalize(cobol);
		assertTrue(result.source.contains("           CONTINUE\n"), "Non-terminal EXIT should be rewritten to CONTINUE");
		assertTrue(result.source.contains("       EDIT-DATE-CCYYMMDD-EXIT.\n           EXIT."),
				"Terminal EXIT before paragraph header must remain EXIT");
		// The standalone '.' after COPY ... . must NOT be commented out as an empty sentence.
		assertFalse(result.source.contains("      *>           ."),
				"Period following COPY ... . must be preserved for expanded copybook");
	}

	@Test
	void cicsNormalizerRewritesTestNumvalAndTestNumvalCWithCol72Wrapping() {
		String cobol = String.join("\n",
				"       IDENTIFICATION DIVISION.",
				"       PROGRAM-ID. P2.",
				"       PROCEDURE DIVISION.",
				"           IF FUNCTION TEST-NUMVAL (WS-EDIT-DATE-MM) = 0",
				"              CONTINUE",
				"           END-IF.",
				"           IF FUNCTION TEST-NUMVAL-C(ACUP-NEW-CASH-CREDIT-LIMIT-X) = 0",
				"              CONTINUE",
				"           END-IF.",
				"");
		CicsNormalizer.Result result = CicsNormalizer.normalize(cobol);
		assertFalse(result.source.contains("TEST-NUMVAL"), "TEST-NUMVAL and TEST-NUMVAL-C should both be rewritten");
		assertTrue(result.source.contains("\"ALSM$TESTNUMVALC\""), "Expected ALSM$TESTNUMVALC marker");
		for (String line : result.source.split("\r?\n")) {
			if (!line.trim().isEmpty() && !line.startsWith("      *")) {
				assertTrue(line.length() <= 72, "Fixed-format line exceeded col 72: " + line);
			}
		}
	}

	@Test
	void numValCMatchesStandardCurrencyCommaAndTrailingMinusSemantics() {
		CobolFunction fn = new CobolFunction();
		assertEquals(1234.56, fn.numValC("$1,234.56"), 0.0001);
		assertEquals(-1234.56, fn.numValC("$1,234.56-"), 0.0001);
		assertEquals(-1234.56, fn.numValC("$1,234.56CR"), 0.0001);
		assertEquals(-50.25, fn.numValC("50.25DB"), 0.0001);
		assertEquals(500.0, fn.numValC(" + 500.00 "), 0.0001);
		assertEquals(0.0, fn.numValC("0.00"), 0.0001);
		assertEquals(0.0, fn.numValC(""), 0.0001);
	}
}
