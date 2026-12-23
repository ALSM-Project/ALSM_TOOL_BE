package com.res.cobol;

import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertTrue;

import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.Path;

import org.junit.jupiter.api.Test;
import org.junit.jupiter.api.io.TempDir;

/** HANDLE CONDITION / HANDLE ABEND routes, FORMATTIME options and RECEIVE MAP without INTO. */
class CicsHandlersTest {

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
				"       01  WS-REC      PIC X(20).",
				"       01  WS-KEY      PIC X(8).",
				"       01  WS-ABS      PIC S9(15) COMP-3.",
				"       01  WS-DATE     PIC X(10).",
				"       01  WS-TIME     PIC X(8).",
				"       01  CSGN0AI.",
				"           05 USERIDI  PIC X(8).",
				"       PROCEDURE DIVISION.") + "\n";
		Files.write(project.resolve(id.toLowerCase() + ".cbl"),
				(head + String.join("\n", procedure) + "\n").getBytes(StandardCharsets.UTF_8));
		ConverterRun.convert(project, temp);
		return GeneratedJava.read(temp, Character.toUpperCase(id.charAt(0)) + id.substring(1).toLowerCase() + "Tasklet.java");
	}

	@Test
	void handleConditionAndAbendRegisterTheirParagraphsAndFailingCommandsDispatch() throws Exception {
		String java = tasklet("HANDLERS",
				"       MAIN-PARA.",
				"           EXEC CICS HANDLE ABEND LABEL(ABEND-ROUTINE) END-EXEC",
				"           EXEC CICS HANDLE CONDITION PGMIDERR(PGM-ERR-PARA) END-EXEC",
				"           EXEC CICS READ FILE('ACCTDAT') INTO(WS-REC) RIDFLD(WS-KEY) END-EXEC",
				"           EXEC CICS RETURN END-EXEC.",
				"       PGM-ERR-PARA.",
				"           MOVE 'X' TO WS-KEY.",
				"           EXEC CICS RETURN END-EXEC.",
				"       ABEND-ROUTINE.",
				"           EXEC CICS ABEND ABCODE('9999') END-EXEC.");
		assertTrue(java.contains("handleAbend(() -> perform__(P__abendRoutine, P__END__))"), java);
		assertTrue(java.contains("handleCondition(\"PGMIDERR\", () -> perform__(P__pgmErrPara, P__END__))"), java);
		assertTrue(java.contains("CicsRuntime.current().dispatchCondition();"), java);
		assertTrue(java.contains("Kind.HANDLER"), java);
		assertFalse(java.contains("UNSUPPORTED CICS: HANDLE ABEND"), java);
	}

	@Test
	void aProgramWithoutHandlersKeepsItsExecuteAsItWas() throws Exception {
		String java = tasklet("PLAIN",
				"       MAIN-PARA.",
				"           EXEC CICS READ FILE('ACCTDAT') INTO(WS-REC) RIDFLD(WS-KEY) END-EXEC",
				"           EXEC CICS RETURN END-EXEC.");
		assertFalse(java.contains("dispatchCondition"), java);
		assertFalse(java.contains("cicsHandler__"), java);
	}

	@Test
	void formatTimeFillsTheDateAndTimeOptionsWithTheirSeparators() throws Exception {
		String java = tasklet("FMTTIME",
				"       MAIN-PARA.",
				"           EXEC CICS ASKTIME ABSTIME(WS-ABS) END-EXEC",
				"           EXEC CICS FORMATTIME ABSTIME(WS-ABS)",
				"                YYYYMMDD(WS-DATE) DATESEP('-')",
				"                TIME(WS-TIME) TIMESEP(':') END-EXEC",
				"           EXEC CICS RETURN END-EXEC.");
		assertTrue(java.contains("formatTime(") && java.contains("\"yyyy-MM-dd\""), java);
		assertTrue(java.contains("\"HH:mm:ss\""), java);
	}

	@Test
	void receiveMapWithoutIntoFillsTheSymbolicInputMap() throws Exception {
		String java = tasklet("RECVMAP",
				"       MAIN-PARA.",
				"           EXEC CICS RECEIVE MAP('CSGN0A') MAPSET('CSGN00') END-EXEC",
				"           EXEC CICS RETURN END-EXEC.");
		assertTrue(java.contains("getCsgn0ai().write("), java);
	}
}
