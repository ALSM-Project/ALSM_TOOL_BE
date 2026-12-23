package com.res.cobol;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertTrue;

import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.Path;
import java.util.List;

import org.junit.jupiter.api.Test;
import org.junit.jupiter.api.io.TempDir;

import com.jayway.jsonpath.DocumentContext;

/**
 * Numeric storage must follow COBOL, not the digit count: the expected figures below are what GnuCOBOL 3.1.2
 * printed for the same source (LENGTH OF, MOVE into a narrower picture, COMPUTE ROUNDED into a narrower
 * picture, VALUE on a COMP-3 item). A signed DISPLAY item takes no byte for its sign, COMP is 2/4/8 bytes,
 * COMP-3 is digits / 2 + 1 bytes, a MOVE keeps only what the picture holds and a COMP-3 VALUE is applied.
 */
class NumericStorageTest {

	@TempDir
	Path temp;

	private static String program(String id, boolean withGroup) {
		String group = withGroup ? String.join("\n",
				"       01  REC.",
				"           05  A-DISP-S     PIC S9(10)V99.",
				"           05  B-COMP3-S    PIC S9(10)V99 COMP-3.",
				"           05  C-COMP-S     PIC S9(4) COMP.",
				"           05  D-DISP-U     PIC 9(5)V99.",
				"           05  E-COMP3-U    PIC 9(5) COMP-3.",
				"           05  F-COMP-9     PIC S9(9) COMP.",
				"           05  G-COMP-18    PIC S9(18) COMP.") + "\n" : "";
		return String.join("\n",
				"       IDENTIFICATION DIVISION.",
				"       PROGRAM-ID. " + id + ".",
				"       DATA DIVISION.",
				"       WORKING-STORAGE SECTION.") + "\n" + group + String.join("\n",
				"       01  X1               PIC S9(5)V99 VALUE -12345.67.",
				"       01  X2               PIC S9(7)V99 COMP-3 VALUE 1234.56.",
				"       01  R1               PIC S9(3)V99.",
				"       01  R2               PIC 9(3).",
				"       PROCEDURE DIVISION.",
				withGroup ? "           DISPLAY LENGTH OF REC." : "           DISPLAY 'NO GROUP'.",
				"           MOVE X1 TO R1.",
				"           MOVE X2 TO R2.",
				"           COMPUTE R1 ROUNDED = X1 / 7.",
				"           STOP RUN.",
				"");
	}

	private static final String CHECKS = String.join("\n",
			"	public java.util.List<String> check() {",
			"		java.util.List<String> failed = new java.util.ArrayList<>();",
			"		if (model.getX2() == null || model.getX2().compareTo(new java.math.BigDecimal(\"1234.56\")) != 0)",
			"			failed.add(\"VALUE on COMP-3: \" + model.getX2());",
			"		model.setR1(model.getX1());",
			"		if (model.getR1().compareTo(new java.math.BigDecimal(\"-345.67\")) != 0) failed.add(\"MOVE S9(5)V99 to S9(3)V99: \" + model.getR1());",
			"		model.setR2(model.getX2());",
			"		if (model.getR2() != 234) failed.add(\"MOVE S9(7)V99 to 9(3): \" + model.getR2());",
			"		model.setR1(new java.math.BigDecimal(\"-1763.67\"));",
			"		if (model.getR1().compareTo(new java.math.BigDecimal(\"-763.67\")) != 0) failed.add(\"high-order digits: \" + model.getR1());",
			"		model.setR2(new java.math.BigDecimal(\"-5\"));",
			"		if (model.getR2() != 5) failed.add(\"an unsigned item loses the sign: \" + model.getR2());",
			"		return failed;",
			"	}");

	private String convert(String id, boolean withGroup) throws Exception {
		Path project = temp.resolve("project-" + id);
		Files.createDirectories(project);
		Files.write(project.resolve(id.toLowerCase() + ".cob"), program(id, withGroup).getBytes(StandardCharsets.US_ASCII));
		DocumentContext report = ConverterRun.convert(project, temp);
		assertEquals(Integer.valueOf(1), report.read("$.converted", Integer.class),
				String.valueOf((Object) report.read("$.failures", Object.class)));
		return GeneratedJava.read(temp, Character.toUpperCase(id.charAt(0)) + id.substring(1).toLowerCase() + "Model.java");
	}

	@Test
	void fieldsTakeTheBytesCobolGivesThemAndMovesKeepOnlyThePicture() throws Exception {
		String model = convert("NUMSTOR1", true);
		// LENGTH OF REC is 43 in COBOL: 12 + 7 + 2 + 7 + 3 + 4 + 8.
		assertTrue(model.contains("aDispS = record.subSequence(0,12)"), model);
		assertTrue(model.contains("bComp3S = record.subSequence(12,19)"), model);
		assertTrue(model.contains("cCompS = record.subSequence(19,21)"), model);
		assertTrue(model.contains("dDispU = record.subSequence(21,28)"), model);
		assertTrue(model.contains("eComp3U = record.subSequence(28,31)"), model);
		assertTrue(model.contains("fComp_9 = record.subSequence(31,35)"), model);
		assertTrue(model.contains("gComp_18 = record.subSequence(35,43)"), model);
		assertTrue(model.contains("new Record(Record.spaces(43))"), model);

		List<String> failed = GeneratedJava.run(temp, model, "Numstor1", CHECKS);
		assertTrue(failed.isEmpty(), failed.toString());
	}

	@Test
	void aProgramWithoutGroupsGetsTheSameNumericBehaviour() throws Exception {
		String model = convert("NUMSTOR2", false);
		List<String> failed = GeneratedJava.run(temp, model, "Numstor2", CHECKS);
		assertTrue(failed.isEmpty(), failed.toString());
	}

	private static final String BINARY_CHECKS = String.join("\n",
			"	public java.util.List<String> check() throws Exception {",
			"		java.util.List<String> failed = new java.util.ArrayList<>();",
			"		for (int x = 0; x < 256; x++)",
			"			for (int y = 0; y < 256; y++) {",
			"				byte[] data = { (byte) x, (byte) y };",
			"				String text = jp.co.alsm.common.Record.text(data, 0, 2);",
			"				if (!java.util.Arrays.equals(jp.co.alsm.common.Record.bytes(text), data))",
			"					failed.add(\"bytes \" + x + \" \" + y + \" do not survive text and back\");",
			"			}",
			"		byte[] japanese = \"\u65e5\u672c\u8a9e ABC\".getBytes(\"MS932\");",
			"		if (!jp.co.alsm.common.Record.text(japanese, 0, japanese.length).equals(\"\u65e5\u672c\u8a9e ABC\"))",
			"			failed.add(\"Japanese text is no longer text\");",
			"		if (!jp.co.alsm.common.Record.text(new byte[] { (byte) 0xFF }, 0, 1).equals(\"\u00ff\"))",
			"			failed.add(\"HIGH-VALUES is no longer U+00FF\");",
			"		return failed;",
			"	}");

	@Test
	void everyByteOfARecordSurvivesTheTextConversion() throws Exception {
		String model = convert("NUMSTOR3", true);
		List<String> failed = GeneratedJava.run(temp, model, "Numstor3", BINARY_CHECKS);
		assertTrue(failed.isEmpty(), failed.toString());
	}

	private static final String INSPECT_CHECKS = String.join("\n",
			"	private static void is(java.util.List<String> failed, String what, Object got, Object want) {",
			"		if (!String.valueOf(got).equals(String.valueOf(want)))",
			"			failed.add(what + \": got [\" + got + \"] want [\" + want + \"]\");",
			"	}",
			"	public java.util.List<String> check() throws Exception {",
			"		java.util.List<String> failed = new java.util.ArrayList<>();",
			"		String text = \"AAAA-BBBB-AAAA\";",
			"		// REPLACING FIRST 'B' BY 'y' ALL 'A' BY 'z' BEFORE INITIAL '-'",
			"		is(failed, \"first+all before\", new jp.co.alsm.helper.CobolString(text).first().replace(\"B\", \"y\").all().before(\"-\").replace(\"A\", \"z\").toString(), \"zzzz-yBBB-AAAA\");",
			"		// BEFORE INITIAL of a delimiter that is not there reaches the end",
			"		is(failed, \"before missing\", new jp.co.alsm.helper.CobolString(text).all().before(\"Q\").replace(\"A\", \"z\").toString(), \"zzzz-BBBB-zzzz\");",
			"		// CONVERTING ... AFTER INITIAL 'A' leaves the first A",
			"		is(failed, \"convert after\", new jp.co.alsm.helper.CobolString(text).after(\"A\").convert(\"AB-\", \"12 \").toString(), \"A111 2222 1111\");",
			"		// phrases run in one pass: a replaced character is not looked at again",
			"		is(failed, \"one pass\", new jp.co.alsm.helper.CobolString(\"AB\").all().replace(\"A\", \"B\").all().replace(\"B\", \"C\").toString(), \"BC\");",
			"		is(failed, \"tally leading\", new jp.co.alsm.helper.CobolString(text).leading().tally(\"A\").tallyCount(), 4);",
			"		// UNSTRING: the pointer is 1-based, the fields after the end of the source stay untouched",
			"		jp.co.alsm.helper.CobolString u = new jp.co.alsm.helper.CobolString(\"ONLYONE\").delimitedBy(\",\").unString(1);",
			"		is(failed, \"first field\", u.getUnString(), \"ONLYONE\");",
			"		is(failed, \"no more\", u.moreUnString(), false);",
			"		is(failed, \"pointer\", u.getUnStringPointer(), 8);",
			"		// a numeric-edited item gives back the number its text stands for",
			"		is(failed, \"de-edit comma\", jp.co.alsm.helper.NumericEdit.deEdit(\" 1,234.50\"), \"1234.50\");",
			"		is(failed, \"de-edit sign\", jp.co.alsm.helper.NumericEdit.deEdit(\"$12.5-\"), \"-12.5\");",
			"		is(failed, \"de-edit CR\", jp.co.alsm.helper.NumericEdit.deEdit(\"   0.30CR\"), \"-0.30\");",
			"		is(failed, \"de-edit blank\", jp.co.alsm.helper.NumericEdit.deEdit(\"      .  \"), \"0\");",
			"		return failed;",
			"	}");

	@Test
	void inspectRunsInOnePassAndUnstringKeepsItsPointerAndUnusedFields() throws Exception {
		String model = convert("NUMSTOR3", true);
		List<String> failed = GeneratedJava.run(temp, model, "Numstor3", INSPECT_CHECKS);
		assertTrue(failed.isEmpty(), failed.toString());
	}
}
