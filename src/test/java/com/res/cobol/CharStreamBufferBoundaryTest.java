package com.res.cobol;

import static org.junit.jupiter.api.Assertions.assertEquals;

import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.Path;

import org.junit.jupiter.api.Test;
import org.junit.jupiter.api.io.TempDir;

import com.jayway.jsonpath.DocumentContext;

/**
 * The preprocessor writes a '# n "file"' marker line (with the absolute path) around every COPY, and the
 * char stream strips those while reading. A marker or token that straddled a refill of the stream's small
 * ring buffer used to corrupt the text, so the same source converted or failed with a ParseException
 * depending only on how long the project path was. Varying the path length moves every marker relative to
 * the buffer boundaries.
 */
class CharStreamBufferBoundaryTest {

	@TempDir
	Path temp;

	private static String copybook(int n) {
		StringBuilder sb = new StringBuilder();
		sb.append("       01  GRP").append(n).append(".\n");
		sb.append("           05  FLAG").append(n).append("        PIC X(10).\n");
		for (int i = 0; i < 18; i++) {
			sb.append("               88  HTML-").append(n).append('-').append(i).append('\n');
			sb.append("                   VALUE '<td style=\"width:").append(10 + i)
					.append("%; padding:0px 5px; background-color:#f2f2f2;\">'.\n");
		}
		return sb.toString();
	}

	private static String program() {
		StringBuilder sb = new StringBuilder();
		sb.append("       IDENTIFICATION DIVISION.\n       PROGRAM-ID. BOUNDARY.\n       DATA DIVISION.\n");
		sb.append("       WORKING-STORAGE SECTION.\n");
		sb.append("       01  WS-CODE         PIC X(02).\n");
		for (int n = 1; n <= 6; n++) {
			sb.append("       COPY CPY").append(n).append(".\n");
			sb.append("       01  WS-FILL").append(n).append("       PIC X(08) VALUE 'FILLER'.\n");
		}
		sb.append("       PROCEDURE DIVISION.\n");
		sb.append("           EVALUATE WS-CODE\n");
		for (int i = 0; i < 12; i++) {
			sb.append("             WHEN '").append(String.format("%02d", i)).append("'\n");
			sb.append("               DISPLAY 'ERROR READING FILE").append(i).append("'\n");
		}
		sb.append("             WHEN OTHER\n               DISPLAY 'ERROR OTHER'\n           END-EVALUATE.\n");
		sb.append("           STOP RUN.\n");
		return sb.toString();
	}

	@Test
	void conversionDoesNotDependOnPathLength() throws Exception {
		StringBuilder pad = new StringBuilder();
		for (int length = 0; length < 48; length += 3) {
			Path work = temp.resolve("w" + length);
			Path project = work.resolve("p" + pad);
			Path copies = project.resolve("copybooks-" + pad);
			Files.createDirectories(copies);
			for (int n = 1; n <= 6; n++)
				Files.write(copies.resolve("CPY" + n + ".cpy"), copybook(n).getBytes(StandardCharsets.US_ASCII));
			Files.write(project.resolve("boundary.cbl"), program().getBytes(StandardCharsets.US_ASCII));
			DocumentContext report = ConverterRun.convert(project, work);
			assertEquals(Integer.valueOf(1), report.read("$.converted", Integer.class),
					"path padding " + length + ": " + report.read("$.failures", Object.class));
			pad.append("xxx");
		}
	}
}
