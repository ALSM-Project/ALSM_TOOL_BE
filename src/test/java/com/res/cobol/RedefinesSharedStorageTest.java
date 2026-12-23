package com.res.cobol;

import static org.junit.jupiter.api.Assertions.assertTrue;

import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.Path;
import java.util.List;

import org.junit.jupiter.api.Test;
import org.junit.jupiter.api.io.TempDir;

/** A 01 group that REDEFINES a COMP item is the same bytes, not a separate record. */
class RedefinesSharedStorageTest {

	@TempDir
	Path temp;

	@Test
	void groupRedefiningACompItemUsesTheItsRecord() throws Exception {
		Path project = temp.resolve("project");
		Files.createDirectories(project);
		String cobol = String.join("\n",
				"       IDENTIFICATION DIVISION.",
				"       PROGRAM-ID. REDEF01.",
				"       DATA DIVISION.",
				"       WORKING-STORAGE SECTION.",
				"       01  IO-STAT2            PIC X VALUE '3'.",
				"       01  TWO-BYTES-BINARY    PIC 9(4) BINARY.",
				"       01  TWO-BYTES-ALPHA     REDEFINES TWO-BYTES-BINARY.",
				"           05  TWO-BYTES-LEFT  PIC X.",
				"           05  TWO-BYTES-RIGHT PIC X.",
				"       PROCEDURE DIVISION.",
				"           MOVE 0        TO TWO-BYTES-BINARY.",
				"           MOVE IO-STAT2 TO TWO-BYTES-RIGHT.",
				"           DISPLAY TWO-BYTES-BINARY.",
				"           STOP RUN.");
		Files.write(project.resolve("redef01.cbl"), cobol.getBytes(StandardCharsets.UTF_8));
		ConverterRun.convert(project, temp);
		String model = new String(Files.readAllBytes(
				temp.resolve("out/src/main/java/t/p/jobs/redef01/Redef01Model.java")), StandardCharsets.UTF_8);
		assertTrue(model.contains("public TwoBytesAlpha(Record shared__)"), model);
		assertTrue(model.contains("record = shared__;"), model);
		assertTrue(model.contains("twoBytesAlpha = new TwoBytesAlpha(recordTwoBytesBinary);"), model);
		// the item's Record is created before the group is built on it
		assertTrue(model.indexOf("recordTwoBytesBinary =") < model.indexOf("twoBytesAlpha = new TwoBytesAlpha(recordTwoBytesBinary);"), model);
	}

	// The Model's @Getter (Lombok) is not on the check classpath, so the group is reached by reflection.
	private static final String CHECKS = String.join("\n",
			"	private Object group() throws Exception {",
			"		java.lang.reflect.Field f = model.getClass().getDeclaredField(\"twoBytesAlpha\");",
			"		f.setAccessible(true);",
			"		return f.get(model);",
			"	}",
			"	public java.util.List<String> check() throws Exception {",
			"		java.util.List<String> failed = new java.util.ArrayList<>();",
			"		Object g = group();",
			"		model.setTwoBytesBinary(0);",
			"		g.getClass().getMethod(\"setTwoBytesRight\", String.class).invoke(g, \"3\");",
			"		if (!\"51\".equals(String.valueOf(model.getTwoBytesBinary()))) failed.add(\"MOVE to the redefining group must show in the COMP item: \" + model.getTwoBytesBinary());",
			"		model.setTwoBytesBinary(65);",
			"		Object right = g.getClass().getMethod(\"getTwoBytesRight\").invoke(g);",
			"		if (!\"A\".equals(right)) failed.add(\"MOVE to the COMP item must show in the group: [\" + right + \"]\");",
			"		return failed;",
			"	}");

	@Test
	void aMoveToEitherViewShowsInTheOther() throws Exception {
		Path project = temp.resolve("project2");
		Files.createDirectories(project);
		String cobol = String.join("\n",
				"       IDENTIFICATION DIVISION.",
				"       PROGRAM-ID. REDEF02.",
				"       DATA DIVISION.",
				"       WORKING-STORAGE SECTION.",
				"       01  TWO-BYTES-BINARY    PIC 9(4) BINARY.",
				"       01  TWO-BYTES-ALPHA     REDEFINES TWO-BYTES-BINARY.",
				"           05  TWO-BYTES-LEFT  PIC X.",
				"           05  TWO-BYTES-RIGHT PIC X.",
				"       PROCEDURE DIVISION.",
				"           MOVE 0 TO TWO-BYTES-BINARY.",
				"           MOVE '3' TO TWO-BYTES-RIGHT.",
				"           DISPLAY TWO-BYTES-BINARY.",
				"           STOP RUN.");
		Files.write(project.resolve("redef02.cbl"), cobol.getBytes(StandardCharsets.UTF_8));
		ConverterRun.convert(project, temp);
		String model = GeneratedJava.read(temp, "Redef02Model.java");
		List<String> failed = GeneratedJava.run(temp, model, "Redef02", CHECKS);
		assertTrue(failed.isEmpty(), failed.toString());
	}
}
