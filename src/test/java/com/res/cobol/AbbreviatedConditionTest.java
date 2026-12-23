package com.res.cobol;

import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertTrue;

import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.Path;

import org.junit.jupiter.api.Test;
import org.junit.jupiter.api.io.TempDir;

/**
 * COBOL lets a condition repeat its subject and operator: "IF S = '00' OR '23'" means
 * "S = '00' OR S = '23'". The second operand used to come out as "<=" (a table index was read as an operator).
 */
class AbbreviatedConditionTest {

	@TempDir
	Path temp;

	private String generate(String... procedure) throws Exception {
		Path project = temp.resolve("project");
		Files.createDirectories(project);
		StringBuilder cobol = new StringBuilder(String.join("\n",
				"       IDENTIFICATION DIVISION.",
				"       PROGRAM-ID. ABBRCOND.",
				"       DATA DIVISION.",
				"       WORKING-STORAGE SECTION.",
				"       01  WS-STATUS      PIC XX VALUE SPACES.",
				"       01  WS-ANSWER      PIC X VALUE SPACES.",
				"       01  WS-NUM         PIC 9(4) VALUE 0.",
				"       01  WS-RESULT      PIC 9(4) VALUE 0.",
				"       PROCEDURE DIVISION."));
		for (String line : procedure) {
			cobol.append('\n').append(line);
		}
		cobol.append("\n           STOP RUN.");
		Files.write(project.resolve("abbrcond.cbl"), cobol.toString().getBytes(StandardCharsets.UTF_8));
		ConverterRun.convert(project, temp);
		Path tasklet = temp.resolve("out/src/main/java/t/p/jobs/abbrcond/AbbrcondTasklet.java");
		return new String(Files.readAllBytes(tasklet), StandardCharsets.UTF_8);
	}

	@Test
	void repeatedEqualityKeepsTheEqualityOperator() throws Exception {
		String java = generate(
				"           IF WS-STATUS = '00' OR '23'",
				"               MOVE 1 TO WS-RESULT",
				"           END-IF.");
		System.out.println("=== OR ===\n" + java);
		assertFalse(java.contains("Compare.le("), java);
		assertTrue(java.contains("\"00\"") && java.contains("\"23\""), java);
	}

	@Test
	void repeatedInequalityAndNegationAreKept() throws Exception {
		String java = generate(
				"           IF WS-STATUS NOT = '00' AND '04'",
				"               MOVE 1 TO WS-RESULT",
				"           END-IF.",
				"           IF WS-ANSWER = 'Y' OR 'y'",
				"               MOVE 2 TO WS-RESULT",
				"           END-IF.",
				"           IF WS-NUM > 5 AND < 10",
				"               MOVE 3 TO WS-RESULT",
				"           END-IF.",
				"           IF WS-ANSWER = 'N' OR NOT 'x'",
				"               MOVE 4 TO WS-RESULT",
				"           END-IF.");
		System.out.println("=== MORE ===\n" + java);
		assertFalse(java.contains("Compare.le(model.getWsStatus()"), java);
	}

	@Test
	void evaluateWhenAndSpacesOrLowValuesKeepTheirOperators() throws Exception {
		String java = generate(
				"           EVALUATE TRUE",
				"               WHEN WS-ANSWER = 'Y' OR 'y'",
				"                   MOVE 1 TO WS-RESULT",
				"               WHEN WS-ANSWER = 'N' OR 'n'",
				"                   MOVE 2 TO WS-RESULT",
				"               WHEN OTHER",
				"                   MOVE 3 TO WS-RESULT",
				"           END-EVALUATE.",
				"           IF WS-STATUS NOT = SPACES AND LOW-VALUES",
				"               MOVE 4 TO WS-RESULT",
				"           END-IF.");
		System.out.println("=== EVAL ===\n" + java);
		assertFalse(java.contains("Compare.le("), java);
		assertTrue(java.contains("Compare.eq(model.getWsAnswer(),\"Y\") || Compare.eq(model.getWsAnswer(),\"y\")"), java);
	}
}
