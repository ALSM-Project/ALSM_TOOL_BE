package com.res.cobol;

import static org.junit.jupiter.api.Assertions.assertArrayEquals;
import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertFalse;

import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.Path;
import java.util.List;
import java.util.stream.Collectors;
import java.util.stream.Stream;

import org.junit.jupiter.api.Test;
import org.junit.jupiter.api.io.TempDir;

import com.jayway.jsonpath.DocumentContext;
import com.jayway.jsonpath.JsonPath;

class ProjectBatchSelectionTest {
	@TempDir
	Path temp;

	private void program(Path sources, String relativePath, String programId) throws Exception {
		Path destination = sources.resolve(relativePath);
		Files.createDirectories(destination.getParent());
		String code = String.join("\n", "       IDENTIFICATION DIVISION.",
				"       PROGRAM-ID. " + programId + ".",
				"       DATA DIVISION.",
				"       WORKING-STORAGE SECTION.",
				"       01 GROUP-DATA.",
				"          05 FILLER PIC X(4).",
				"          05 COUNTER-A PIC 9(4).",
				"       PROCEDURE DIVISION.",
				"           COMPUTE COUNTER-A = COUNTER-A + 1",
				"           STOP RUN.", "");
		Files.write(destination, code.getBytes(StandardCharsets.UTF_8));
	}

	@Test
	void selectsExactSourcePathsAndGeneratesTheSameSecondProgramAsAnIndependentInvocation() throws Exception {
		Path sources = temp.resolve("sources");
		program(sources, "first/not-its-program-id.cbl", "FIRSTONE");
		program(sources, "second/report.cbl", "SECONDONE");
		program(sources, "another/report.cbl", "UNRELATED");
		Path batch = Files.createDirectory(temp.resolve("batch"));
		Path single = Files.createDirectory(temp.resolve("single"));
		DocumentContext result = ConverterRun.convert(sources, batch, "-only",
				"first/not-its-program-id.cbl,second/report.cbl", "-noverify");
		assertEquals(Integer.valueOf(2), result.read("$.converted", Integer.class));
		assertEquals("second/report.cbl", result.read("$.succeeded[1].file", String.class));
		String directory = result.read("$.succeeded[1].outputDirectory", String.class);
		ConverterRun.convert(sources, single, "-only", "SECONDONE", "-noverify");
		Path batchFiles = batch.resolve("out").resolve(directory);
		List<Path> files;
		try (Stream<Path> listing = Files.list(batchFiles)) {
			files = listing.collect(Collectors.toList());
		}
		assertFalse(files.isEmpty());
		for (Path file : files) {
			assertArrayEquals(Files.readAllBytes(single.resolve("out").resolve(directory).resolve(file.getFileName())),
					Files.readAllBytes(file), file.getFileName().toString());
		}
		DocumentContext individual = JsonPath.parse(batch.resolve("out/program-reports/secondone/conversion_report.json").toFile());
		assertEquals(Integer.valueOf(1), individual.read("$.programs", Integer.class));
		assertEquals("SECONDONE", individual.read("$.succeeded[0].programId", String.class));
	}

	@Test
	void outputFolderCollisionsDoNotOverwriteAnUnrelatedSuccess() throws Exception {
		Path sources = temp.resolve("sources");
		program(sources, "first/collision.cbl", "PAY-ROLL");
		program(sources, "second/collision.cbl", "PAYROLL");
		program(sources, "first/other.cbl", "SAFEJOB");
		DocumentContext result = ConverterRun.convert(sources, temp, "-only",
				"first/collision.cbl,second/collision.cbl,first/other.cbl", "-noverify");
		assertEquals(Integer.valueOf(1), result.read("$.converted", Integer.class));
		assertEquals(Integer.valueOf(2), result.read("$.failed", Integer.class));
		assertEquals("SAFEJOB", result.read("$.succeeded[0].programId", String.class));
		assertFalse(Files.exists(temp.resolve("out/src/main/java/t/p/jobs/payroll")));
	}
}
