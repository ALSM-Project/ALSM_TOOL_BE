package com.res.cobol;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertNotNull;
import static org.junit.jupiter.api.Assertions.assertThrows;
import static org.junit.jupiter.api.Assertions.assertTrue;

import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.Path;
import java.util.List;

import org.junit.jupiter.api.Test;
import org.junit.jupiter.api.io.TempDir;

import com.jayway.jsonpath.DocumentContext;
import com.res.cobol.cics.CicsCommand;

/**
 * Verifies P1/P2/P3 CICS command preservation, typed Java code generation, and report telemetry.
 */
class CicsSemanticModernizationTest {

	@TempDir
	Path temp;

	@Test
	void preservesAllCicsCommandsAndOptionsWithoutSilentlyDroppingToContinue() {
		String cobol = String.join("\n",
				"       IDENTIFICATION DIVISION.",
				"       PROGRAM-ID. CICSDEMO.",
				"       DATA DIVISION.",
				"       WORKING-STORAGE SECTION.",
				"       01  WS-KEY         PIC X(11) VALUE '00000000001'.",
				"       01  WS-REC         PIC X(80) VALUE SPACES.",
				"       01  WS-RESP        PIC S9(8) COMP VALUE 0.",
				"       01  WS-RESP2       PIC S9(8) COMP VALUE 0.",
				"       01  WS-APPLID      PIC X(8)  VALUE SPACES.",
				"       PROCEDURE DIVISION.",
				"           EXEC CICS READ",
				"                FILE('ACCTDAT')",
				"                RIDFLD(WS-KEY)",
				"                INTO(WS-REC)",
				"                UPDATE",
				"                RESP(WS-RESP)",
				"                RESP2(WS-RESP2)",
				"           END-EXEC.",
				"           EXEC CICS STARTBR FILE('ACCTDAT') RIDFLD(WS-KEY)",
				"                GTEQ END-EXEC.",
				"           EXEC CICS READNEXT FILE('ACCTDAT') INTO(WS-REC)",
				"                END-EXEC.",
				"           EXEC CICS REWRITE FILE('ACCTDAT') FROM(WS-REC)",
				"                END-EXEC.",
				"           EXEC CICS ASSIGN APPLID(WS-APPLID) END-EXEC.",
				"           EXEC CICS SYNCPOINT END-EXEC.",
				"           EXEC CICS SEND MAP('COACTUA') MAPSET('COACTUP')",
				"                ERASE FREEKB END-EXEC.",
				"           EXEC CICS RETURN TRANSID('CA00')",
				"                COMMAREA(WS-REC) END-EXEC.",
				"           STOP RUN.");

		CicsNormalizer.Result res = CicsNormalizer.normalize(cobol);
		List<CicsCommand> cmds = res.cicsCommands;
		assertEquals(8, cmds.size());

		assertEquals(CicsCommand.OperationType.READ, cmds.get(0).getOperation());
		assertEquals("'ACCTDAT'", cmds.get(0).getFile());
		assertEquals("WS-KEY", cmds.get(0).getRidfld());
		assertEquals("WS-REC", cmds.get(0).getInto());
		assertTrue(cmds.get(0).isUpdate());
		assertEquals("WS-RESP", cmds.get(0).getResp());
		assertEquals("WS-RESP2", cmds.get(0).getResp2());

		assertEquals(CicsCommand.OperationType.STARTBR, cmds.get(1).getOperation());
		assertEquals(CicsCommand.OperationType.READNEXT, cmds.get(2).getOperation());
		assertEquals(CicsCommand.OperationType.REWRITE, cmds.get(3).getOperation());
		assertEquals(CicsCommand.OperationType.ASSIGN, cmds.get(4).getOperation());
		assertEquals(CicsCommand.OperationType.SYNCPOINT, cmds.get(5).getOperation());
		assertEquals(CicsCommand.OperationType.SEND_MAP, cmds.get(6).getOperation());
		assertEquals(CicsCommand.OperationType.RETURN, cmds.get(7).getOperation());

		assertFalse(res.source.contains("REPLACED_WITH_CONTINUE"));
		// Idempotent if normalized a second time
		CicsNormalizer.Result second = CicsNormalizer.normalize(res.source);
		assertEquals(0, second.cicsCommands.size());
	}

	@Test
	void generatesCicsRuntimeCallsAndTelemetryInConversionReport() throws Exception {
		Path project = temp.resolve("project");
		Files.createDirectories(project);
		String cobol = String.join("\n",
				"       IDENTIFICATION DIVISION.",
				"       PROGRAM-ID. CICSGEN1.",
				"       DATA DIVISION.",
				"       WORKING-STORAGE SECTION.",
				"       01  WS-KEY         PIC X(11) VALUE '00000000001'.",
				"       01  WS-REC         PIC X(80) VALUE SPACES.",
				"       01  WS-RESP        PIC S9(8) COMP VALUE 0.",
				"       PROCEDURE DIVISION.",
				"           IF EIBCALEN = 0",
				"               EXEC CICS SEND MAP('M1') MAPSET('MS1') ERASE",
				"                    END-EXEC",
				"           ELSE",
				"               EXEC CICS READ FILE('ACCTDAT') RIDFLD(WS-KEY)",
				"                    INTO(WS-REC) RESP(WS-RESP) END-EXEC",
				"           END-IF.",
				"           EXEC CICS RETURN TRANSID('T1') COMMAREA(WS-REC)",
				"           END-EXEC.",
				"           STOP RUN.");
		Files.write(project.resolve("cicsgen1.cbl"), cobol.getBytes(StandardCharsets.UTF_8));

		DocumentContext report = ConverterRun.convert(project, temp);
		assertEquals(Integer.valueOf(1), report.read("$.converted", Integer.class));
		assertEquals("CICS_ONLINE", report.read("$.succeeded[0].programType", String.class));
		assertEquals("COMPLETE", report.read("$.succeeded[0].generationStatus", String.class));
		assertEquals(Boolean.TRUE, report.read("$.succeeded[0].readyToRunEligible", Boolean.class));
		assertEquals(Integer.valueOf(3), report.read("$.succeeded[0].cicsCommandCount", Integer.class));

		Path tasklet = temp.resolve("out/src/main/java/t/p/jobs/cicsgen1/Cicsgen1Tasklet.java");
		assertTrue(Files.exists(tasklet));
		String java = new String(Files.readAllBytes(tasklet), StandardCharsets.UTF_8);
		assertFalse(java.contains("//TODO CICS"), "Generated Java must not emit //TODO CICS stubs");
		assertTrue(java.contains("CicsRuntime.current().sendMap("), java);
		assertTrue(java.contains("CicsRuntime.current().read("), java);
		assertTrue(java.contains("CicsRuntime.current().returnControl("), java);
		assertTrue(java.contains("CicsControlFlowException"), java);
	}
}
