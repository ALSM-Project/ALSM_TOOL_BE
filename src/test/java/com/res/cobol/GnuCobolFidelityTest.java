package com.res.cobol;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertTrue;

import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.Path;

import org.junit.jupiter.api.Test;
import org.junit.jupiter.api.io.TempDir;

import com.jayway.jsonpath.DocumentContext;

/**
 * What GnuCOBOL does and the generated Java must do the same, checked on the generated source:
 * DISPLAY of a numeric item prints every digit of its picture with a leading sign and the decimal point;
 * a 01 item that REDEFINES a 01 group is the group's bytes; ORGANIZATION SEQUENTIAL files are written without
 * line terminators and RECORD VARYING ... DEPENDING ON writes only that many bytes.
 */
class GnuCobolFidelityTest {

	@TempDir
	Path temp;

	private static final String PROGRAM = String.join("\n",
			"       IDENTIFICATION DIVISION.",
			"       PROGRAM-ID. GNUFID1.",
			"       ENVIRONMENT DIVISION.",
			"       INPUT-OUTPUT SECTION.",
			"       FILE-CONTROL.",
			"           SELECT FIXED-FILE ASSIGN TO FIXEDF",
			"                  ORGANIZATION IS SEQUENTIAL.",
			"           SELECT VAR-FILE ASSIGN TO VARF",
			"                  ORGANIZATION IS SEQUENTIAL.",
			"       DATA DIVISION.",
			"       FILE SECTION.",
			"       FD  FIXED-FILE.",
			"       01  FIXED-REC               PIC X(20).",
			"       FD  VAR-FILE",
			"           RECORD IS VARYING IN SIZE FROM 5 TO 40",
			"           DEPENDING ON WS-LEN.",
			"       01  VAR-REC                 PIC X(40).",
			"       WORKING-STORAGE SECTION.",
			"       01  WS-LEN                  PIC 9(4).",
			"       01  WS-ID                   PIC 9(11) VALUE 1.",
			"       01  WS-BAL                  PIC S9(10)V99 VALUE 194.",
			"       01  WS-DATE-GROUP.",
			"           05  WS-YYYY             PIC X(4).",
			"           05  FILLER              PIC X VALUE '-'.",
			"           05  WS-MM               PIC X(2).",
			"       01  WS-DATE REDEFINES WS-DATE-GROUP PIC X(7).",
			"       01  WS-UNSET                PIC X(8).",
			"       PROCEDURE DIVISION.",
			"           DISPLAY 'ID:' WS-ID ' BAL:' WS-BAL.",
			"           MOVE '2025-05' TO WS-DATE.",
			"           DISPLAY WS-YYYY.",
			"           OPEN OUTPUT FIXED-FILE VAR-FILE.",
			"           MOVE 'HELLO' TO FIXED-REC.",
			"           WRITE FIXED-REC.",
			"           MOVE 7 TO WS-LEN.",
			"           MOVE 'ABCDEFG' TO VAR-REC(1:WS-LEN).",
			"           WRITE VAR-REC.",
			"           CLOSE FIXED-FILE VAR-FILE.",
			"           STOP RUN.",
			"");

	@Test
	void numericDisplayRedefinesAliasAndRecordSequentialFiles() throws Exception {
		Path project = temp.resolve("project");
		Files.createDirectories(project);
		Files.write(project.resolve("gnufid1.cob"), PROGRAM.getBytes(StandardCharsets.US_ASCII));
		DocumentContext report = ConverterRun.convert(project, temp);
		assertEquals(Integer.valueOf(1), report.read("$.converted", Integer.class),
				String.valueOf((Object) report.read("$.failures", Object.class)));

		String tasklet = GeneratedJava.read(temp, "Gnufid1Tasklet.java");
		String model = GeneratedJava.read(temp, "Gnufid1Model.java");

		// DISPLAY: 11 digits unsigned, S9(10)V99 with sign and point (00000000001 / +0000000194.00).
		assertTrue(tasklet.contains("CallSupport.display(model.getWsId(), 11, 0, false)"), tasklet);
		assertTrue(tasklet.contains("CallSupport.display(model.getWsBal(), 10, 2, true)"), tasklet);

		// REDEFINES of a 01 group: no separate String, the accessors go through the group's bytes.
		assertTrue(!model.contains("private String wsDate;"), model);
		assertTrue(model.contains("public String getWsDate()"), model);
		assertTrue(model.contains("getDatas()"), model);

		// ORGANIZATION SEQUENTIAL: no line terminator; DEPENDING ON: variable records, length from WS-LEN.
		assertTrue(tasklet.contains("fixedFile = (new FileRecord()).withRecLen(20).withCRLF(false);"), tasklet);
		assertTrue(tasklet.contains(".withCRLF(false).withVariableRecords();"), tasklet);
		assertTrue(tasklet.contains("varFile.write(model.getVarRec(),model.getWsLen());"), tasklet);

		// A PIC X item without VALUE starts as spaces, not null.
		assertTrue(model.contains("setWsUnset(\"        \");"), model);
	}

	private static final String PROGRAM2 = String.join("\n",
			"       IDENTIFICATION DIVISION.",
			"       PROGRAM-ID. GNUFID2.",
			"       ENVIRONMENT DIVISION.",
			"       INPUT-OUTPUT SECTION.",
			"       FILE-CONTROL.",
			"           SELECT ACCT-FILE ASSIGN TO ACCTF",
			"                  ORGANIZATION IS INDEXED",
			"                  ACCESS MODE IS RANDOM",
			"                  RECORD KEY IS FD-ACCT-ID.",
			"       DATA DIVISION.",
			"       FILE SECTION.",
			"       FD  ACCT-FILE.",
			"       01  FD-ACCT-REC.",
			"           05  FD-ACCT-ID          PIC 9(11).",
			"           05  FD-ACCT-DATA        PIC X(20).",
			"       WORKING-STORAGE SECTION.",
			"       01  WS-REC.",
			"           05  WS-A                PIC 9(4).",
			"           05  FILLER              PIC X(6) VALUE ALL '-'.",
			"           05  WS-AMT              PIC -ZZZ,ZZ9.99.",
			"       01  WS-DONE                 PIC X VALUE 'N'.",
			"       LINKAGE SECTION.",
			"       01  PARMS.",
			"           05  PARM-LEN            PIC S9(4) COMP.",
			"           05  PARM-DATE           PIC X(10).",
			"       PROCEDURE DIVISION USING PARMS.",
			"           INITIALIZE WS-REC.",
			"           MOVE 7 TO FD-ACCT-ID.",
			"           READ ACCT-FILE KEY IS FD-ACCT-ID",
			"               INVALID KEY DISPLAY 'NO'.",
			"           IF WS-DONE = 'N'",
			"               NEXT SENTENCE",
			"           ELSE",
			"               DISPLAY 'DONE'",
			"           END-IF.",
			"           DISPLAY 'AFTER'.",
			"           STOP RUN.",
			"");

	@Test
	void keysNextSentenceInitializeParmAndFileAccessMode() throws Exception {
		Path project = temp.resolve("project2");
		Files.createDirectories(project);
		Files.write(project.resolve("gnufid2.cob"), PROGRAM2.getBytes(StandardCharsets.US_ASCII));
		DocumentContext report = ConverterRun.convert(project, temp);
		assertEquals(Integer.valueOf(1), report.read("$.converted", Integer.class),
				String.valueOf((Object) report.read("$.failures", Object.class)));
		String tasklet = GeneratedJava.read(temp, "Gnufid2Tasklet.java");
		String model = GeneratedJava.read(temp, "Gnufid2Model.java");

		// A numeric key is looked up as its digits (00000000007), not as String.valueOf(7).
		assertTrue(tasklet.contains("readByKey(jp.co.alsm.config.CallSupport.display("), tasklet);
		// ACCESS MODE IS RANDOM reaches the file, and an INDEXED file is kept in key order.
		assertTrue(tasklet.contains(".withKey(0,11).withAccessMode(FileRecord.RANDOM_ACCESS)"), tasklet);
		// NEXT SENTENCE leaves the sentence: a labelled block and a break.
		assertTrue(tasklet.contains("sentence__") && tasklet.contains("break sentence__"), tasklet);
		// INITIALIZE leaves FILLER alone: the VALUE ALL '-' filler is not blanked.
		assertTrue(!tasklet.contains("valueOf(4,6"), tasklet);
		// PARM=text of the job reaches the first USING item.
		assertTrue(tasklet.contains("jobParameters.get(\"PARM\")"), tasklet);
		assertTrue(model.contains("------"), model);
	}

	private static final String SIZE_PROGRAM = String.join("\n",
			"       IDENTIFICATION DIVISION.",
			"       PROGRAM-ID. SIZEERR.",
			"       DATA DIVISION.",
			"       WORKING-STORAGE SECTION.",
			"       01  GRP.",
			"           05  G-D   PIC 9(3) VALUE 900.",
			"           05  G-T   PIC 9(2) OCCURS 3 VALUE 95.",
			"       01  A   PIC 9(3) VALUE 900.",
			"       01  Z   PIC 9 VALUE 0.",
			"       PROCEDURE DIVISION.",
			"           ADD 200 TO A ON SIZE ERROR DISPLAY 'SIZE'",
			"               NOT ON SIZE ERROR DISPLAY 'OK'.",
			"           ADD 200 TO G-D ON SIZE ERROR DISPLAY 'SIZE'",
			"               ADD 1 TO A ON SIZE ERROR DISPLAY 'NESTED'",
			"               END-ADD.",
			"           DIVIDE 7 BY Z GIVING A ON SIZE ERROR DISPLAY 'ZERO'.",
			"           STOP RUN.",
			"");

	@Test
	void onSizeErrorTracksTheStoreInsteadOfCallingAMissingMethod() throws Exception {
		Path project = temp.resolve("project3");
		Files.createDirectories(project);
		Files.write(project.resolve("sizeerr.cob"), SIZE_PROGRAM.getBytes(StandardCharsets.US_ASCII));
		DocumentContext report = ConverterRun.convert(project, temp);
		assertEquals(Integer.valueOf(1), report.read("$.converted", Integer.class),
				String.valueOf((Object) report.read("$.failures", Object.class)));
		String tasklet = GeneratedJava.read(temp, "SizeerrTasklet.java"); // also compiles the generated code
		String model = GeneratedJava.read(temp, "SizeerrModel.java");
		assertTrue(!tasklet.contains("__assertException"), tasklet);
		assertTrue(tasklet.contains("SizeError.begin()") && tasklet.contains("SizeError.end(size1__)"), tasklet);
		// The plain item's setter keeps its value when the number does not fit; VALUE on OCCURS fills every element.
		assertTrue(model.contains("CallSupport.fit(") && model.contains(", this.a)"), model);
		assertTrue(model.contains("occ__ < 3"), model);
	}

	private static final String VARYING_PROGRAM = String.join("\n",
			"       IDENTIFICATION DIVISION.",
			"       PROGRAM-ID. VARYRD.",
			"       ENVIRONMENT DIVISION.",
			"       INPUT-OUTPUT SECTION.",
			"       FILE-CONTROL.",
			"           SELECT VF ASSIGN TO VFILE",
			"                  ORGANIZATION IS SEQUENTIAL.",
			"       DATA DIVISION.",
			"       FILE SECTION.",
			"       FD  VF",
			"           RECORD IS VARYING IN SIZE FROM 5 TO 30 CHARACTERS",
			"           DEPENDING ON WS-LEN.",
			"       01  V-REC            PIC X(30).",
			"       WORKING-STORAGE SECTION.",
			"       01  WS-LEN           PIC 9(4).",
			"       01  WS-NAME          PIC X(8).",
			"       PROCEDURE DIVISION.",
			"           OPEN INPUT VF.",
			"           READ VF AT END DISPLAY 'END'.",
			"           MOVE 'ABCDEFGHIJKL' TO WS-NAME.",
			"           CLOSE VF.",
			"           STOP RUN.",
			"");

	@Test
	void readOfAVaryingFileSetsTheLengthAndKeepsTheRestOfTheRecordArea() throws Exception {
		Path project = temp.resolve("project4");
		Files.createDirectories(project);
		Files.write(project.resolve("varyrd.cob"), VARYING_PROGRAM.getBytes(StandardCharsets.US_ASCII));
		DocumentContext report = ConverterRun.convert(project, temp);
		assertEquals(Integer.valueOf(1), report.read("$.converted", Integer.class),
				String.valueOf((Object) report.read("$.failures", Object.class)));
		String tasklet = GeneratedJava.read(temp, "VaryrdTasklet.java");
		String model = GeneratedJava.read(temp, "VaryrdModel.java");
		// The DEPENDING ON item takes the length read; a short record overlays only its own bytes.
		assertTrue(tasklet.contains("CallSupport.overlay(") && tasklet.contains("getLastRecordLength()"), tasklet);
		// A MOVE to PIC X(8) keeps exactly 8 characters.
		assertTrue(model.contains("CallSupport.alnum(value, 8)"), model);
	}

	private static final String USAGE_PROGRAM = String.join("\n",
			"       IDENTIFICATION DIVISION.",
			"       PROGRAM-ID. USAGES.",
			"       DATA DIVISION.",
			"       WORKING-STORAGE SECTION.",
			"       01  G.",
			"           05  A-BIN    PIC S9(4) BINARY.",
			"           05  B-CMP4   PIC 9(9) COMP-4.",
			"           05  C-COMPU  PIC S9(2)V99 COMPUTATIONAL.",
			"           05  D-PACK   PIC S9(7) PACKED-DECIMAL.",
			"           05  E-COMP3  PIC S9(7) COMPUTATIONAL-3.",
			"           05  F-COMP5  PIC S9(4) COMP-5.",
			"           05  H-COMP5  PIC 99 COMP-5.",
			"           05  L-BIG    PIC S9(18) COMP.",
			"       PROCEDURE DIVISION.",
			"           MOVE 12345 TO F-COMP5.",
			"           COMPUTE C-COMPU = F-COMP5 / 3.",
			"           DISPLAY F-COMP5 ' ' H-COMP5.",
			"           STOP RUN.",
			"");

	@Test
	void everyUsageSpellingKeepsItsStorageAndComp5PrintsItsBinaryValue() throws Exception {
		Path project = temp.resolve("project5");
		Files.createDirectories(project);
		Files.write(project.resolve("usages.cob"), USAGE_PROGRAM.getBytes(StandardCharsets.US_ASCII));
		DocumentContext report = ConverterRun.convert(project, temp);
		assertEquals(Integer.valueOf(1), report.read("$.converted", Integer.class),
				String.valueOf((Object) report.read("$.failures", Object.class)));
		String tasklet = GeneratedJava.read(temp, "UsagesTasklet.java");
		String model = GeneratedJava.read(temp, "UsagesModel.java");
		// BINARY, COMP-4 and COMPUTATIONAL are COMP; PACKED-DECIMAL and COMPUTATIONAL-3 are COMP-3.
		assertEquals(4, count(model, ".withOption(\"COMP\")"), model); // A, B, C and L
		assertTrue(count(model, ".withOption(\"COMP-3\")") == 2 && count(model, ".withOption(\"COMP-5\")") == 2, model);
		// COMP-5 sizes by the picture's digits, 1/2/4/8 bytes: PIC 99 is one byte.
		assertTrue(model.contains("subSequence(18,19)") && model.contains("subSequence(19,27)"), model);
		// 10-18 digit binary items are long, and COMP-5 prints sign plus the digits its bytes hold.
		assertTrue(model.contains("public long getLBig()"), model);
		assertTrue(tasklet.contains("displayNative("), tasklet);
		// COBOL divides decimals.
		assertTrue(tasklet.contains("_Math.divide(java.math.BigDecimal.valueOf("), tasklet);
	}

	private static final String REFMOD_PROGRAM = String.join("\n",
			"       IDENTIFICATION DIVISION.",
			"       PROGRAM-ID. REFMODG.",
			"       DATA DIVISION.",
			"       WORKING-STORAGE SECTION.",
			"       01  SRC-AREA.",
			"           05 FILLER           PIC X(30).",
			"       01  HEAD-AREA           PIC X(6).",
			"       01  TAIL-AREA           PIC X(8).",
			"       PROCEDURE DIVISION.",
			"       0000-MAIN.",
			"           MOVE SRC-AREA (1:LENGTH OF HEAD-AREA) TO HEAD-AREA",
			"           MOVE SRC-AREA(LENGTH OF HEAD-AREA + 1:",
			"                LENGTH OF TAIL-AREA) TO TAIL-AREA",
			"           GOBACK.",
			"");

	@Test
	void referenceModificationOfAGroupReadsOnlyThoseCharacters() throws Exception {
		Path project = temp.resolve("project6");
		Files.createDirectories(project);
		Files.write(project.resolve("refmodg.cob"), REFMOD_PROGRAM.getBytes(StandardCharsets.US_ASCII));
		DocumentContext report = ConverterRun.convert(project, temp);
		assertEquals(Integer.valueOf(1), report.read("$.converted", Integer.class),
				String.valueOf((Object) report.read("$.failures", Object.class)));
		String tasklet = GeneratedJava.read(temp, "RefmodgTasklet.java");
		// GROUP(start:length) used to hand over the whole group, so the tail got the head's characters.
		assertTrue(tasklet.contains("CallSupport.slice(model.getSrcArea().toString(),1-1,1-1+6)"), tasklet);
		assertTrue(tasklet.contains("CallSupport.slice(model.getSrcArea().toString(),6 + 1-1,6 + 1-1+8)"), tasklet);
	}

	private static final String REFMOD_WRITE_PROGRAM = String.join("\n",
			"       IDENTIFICATION DIVISION.",
			"       PROGRAM-ID. REFMODW.",
			"       DATA DIVISION.",
			"       WORKING-STORAGE SECTION.",
			"       01  GRP.",
			"           05 G-A              PIC X(5).",
			"           05 G-B              PIC X(5).",
			"       01  TXT                 PIC X(20).",
			"       01  NUM                 PIC 9(8) VALUE 12345678.",
			"       01  OUT-A               PIC X(10).",
			"       PROCEDURE DIVISION.",
			"       0000-MAIN.",
			"           MOVE 'xyz' TO GRP(3:3)",
			"           MOVE 'QQ' TO TXT(19:2)",
			"           MOVE NUM(1:2) TO OUT-A",
			"           MOVE 99 TO NUM(7:2)",
			"           GOBACK.",
			"");

	@Test
	void referenceModificationOnTheTargetKeepsTheItemAndANumericItemReadsAsText() throws Exception {
		Path project = temp.resolve("project7");
		Files.createDirectories(project);
		Files.write(project.resolve("refmodw.cob"), REFMOD_WRITE_PROGRAM.getBytes(StandardCharsets.US_ASCII));
		DocumentContext report = ConverterRun.convert(project, temp);
		assertEquals(Integer.valueOf(1), report.read("$.converted", Integer.class),
				String.valueOf((Object) report.read("$.failures", Object.class)));
		String tasklet = GeneratedJava.read(temp, "RefmodwTasklet.java");
		// A group target replaces only those characters (it used to be overwritten from the start).
		assertTrue(tasklet.contains("CallSupport.splice(model.getGrp().toString(),\"xyz\",3-1,3-1+3)"), tasklet);
		// NUM(1:2) is the two characters, not the number 12 formatted as the whole item.
		assertTrue(!tasklet.contains("new FieldFormat(\"num\",\"9(8)\").format(new FieldFormat(\"num\",\"9(8)\")"), tasklet);
	}

	private static final String LOOP_THEN_SEARCH_PROGRAM = String.join("\n",
			"       IDENTIFICATION DIVISION.",
			"       PROGRAM-ID. LOOPSRCH.",
			"       DATA DIVISION.",
			"       WORKING-STORAGE SECTION.",
			"       01  I                   PIC 9(3) VALUE 0.",
			"       01  J                   PIC 9(3) VALUE 0.",
			"       01  N                   PIC 9(3) VALUE 0.",
			"       01  WANT                PIC 9(2) VALUE 33.",
			"       01  TB.",
			"           05 ENT OCCURS 5 TIMES ASCENDING KEY IS E-KEY",
			"                 INDEXED BY IX.",
			"              10 E-KEY         PIC 9(2).",
			"       PROCEDURE DIVISION.",
			"       0000-MAIN.",
			"           PERFORM UNTIL N >= 2",
			"              ADD 1 TO N",
			"           END-PERFORM",
			"           PERFORM VARYING I FROM 1 BY 1 UNTIL I > 3",
			"              AFTER J FROM 1 BY 2 UNTIL J > 5",
			"              ADD 1 TO N",
			"           END-PERFORM",
			"           SET IX TO 3",
			"           SEARCH ENT",
			"              AT END DISPLAY 'none'",
			"              WHEN E-KEY(IX) = 11 DISPLAY 'found'",
			"           END-SEARCH",
			"           SEARCH ALL ENT",
			"              AT END DISPLAY 'none'",
			"              WHEN E-KEY(IX) = WANT DISPLAY 'found'",
			"           END-SEARCH",
			"           GOBACK.",
			"");

	@Test
	void aPerformUntilDoesNotReverseTheNextConditionAndSearchAllStartsAtTheFirstEntry() throws Exception {
		Path project = temp.resolve("project8");
		Files.createDirectories(project);
		Files.write(project.resolve("loopsrch.cob"), LOOP_THEN_SEARCH_PROGRAM.getBytes(StandardCharsets.US_ASCII));
		DocumentContext report = ConverterRun.convert(project, temp);
		assertEquals(Integer.valueOf(1), report.read("$.converted", Integer.class),
				String.valueOf((Object) report.read("$.failures", Object.class)));
		String tasklet = GeneratedJava.read(temp, "LoopsrchTasklet.java");
		// The loop's reversed test must not leak: a SEARCH WHEN after it came out as Compare.ne.
		assertTrue(tasklet.contains("Compare.eq(model.getTb().getEKey((model.getIx()) - 1),11)"), tasklet);
		assertTrue(!tasklet.contains("Compare.ne(model.getTb().getEKey"), tasklet);
		// The inner PERFORM VARYING ... AFTER variable goes back to its start value when the outer one steps.
		assertTrue(tasklet.contains("model.setI(1 + model.getI()), model.setJ(1))"), tasklet);
		// SEARCH ALL looks at the whole table whatever the index holds.
		assertTrue(tasklet.indexOf("model.setIx(1);") > tasklet.indexOf("Compare.eq(model.getTb().getEKey((model.getIx()) - 1),11)"), tasklet);
	}

	private static final String INIT_CALL_PROGRAM = String.join("\n",
			"       IDENTIFICATION DIVISION.",
			"       PROGRAM-ID. INITCALL.",
			"       DATA DIVISION.",
			"       WORKING-STORAGE SECTION.",
			"       01  REC.",
			"           05 R-FLG            PIC X VALUE 'Y'.",
			"           05 R-NUM            PIC 9(3) VALUE 5.",
			"           05 R-TXT            PIC X(3) VALUE 'ABC'.",
			"       01  RDF.",
			"           05 RD-A             PIC 9(4) VALUE 1234.",
			"           05 RD-B REDEFINES RD-A PIC X(4).",
			"       01  P1                  PIC 9(3) VALUE 1.",
			"       PROCEDURE DIVISION.",
			"       0000-MAIN.",
			"           INITIALIZE REC",
			"           INITIALIZE REC REPLACING NUMERIC BY 7",
			"           INITIALIZE RDF",
			"           CALL 'NOSUCH' USING P1",
			"                ON EXCEPTION DISPLAY 'missing'",
			"                NOT ON EXCEPTION DISPLAY 'called'",
			"           END-CALL",
			"           DISPLAY RETURN-CODE",
			"           GOBACK.",
			"");

	@Test
	void initializeKeepsRedefinesAndOneCharItemsRightAndCallRunsItsExceptionClauses() throws Exception {
		Path project = temp.resolve("project9");
		Files.createDirectories(project);
		Files.write(project.resolve("initcall.cob"), INIT_CALL_PROGRAM.getBytes(StandardCharsets.US_ASCII));
		DocumentContext report = ConverterRun.convert(project, temp);
		assertEquals(Integer.valueOf(1), report.read("$.converted", Integer.class),
				String.valueOf((Object) report.read("$.failures", Object.class)));
		String tasklet = GeneratedJava.read(temp, "InitcallTasklet.java");
		// PIC X(1) is a String: ' ' (a char) went through the int setter and left "3".
		assertTrue(tasklet.contains("setRFlg(\" \")"), tasklet);
		// REPLACING NUMERIC: only the numeric item is set, the text and the flag keep their value.
		assertTrue(tasklet.contains("setRNum(7)"), tasklet);
		assertEquals(1, count(tasklet, "setRTxt("), tasklet);
		// The item that redefines another one is not initialised with its group.
		assertTrue(!tasklet.contains("setRdB("), tasklet);
		// ON EXCEPTION runs when the program is not there, NOT ON EXCEPTION when it was called.
		assertTrue(tasklet.contains("if(CallSupport.available(\"NOSUCH\")) {"), tasklet);
		assertTrue(tasklet.indexOf("\"called\"") < tasklet.indexOf("\"missing\""), tasklet);
		// RETURN-CODE is shared with the called program and shown as S9(9).
		assertTrue(tasklet.contains("setReturnCode__(CallSupport.returnCode())"), tasklet);
		assertTrue(tasklet.contains("CallSupport.display(getReturnCode__(), 9, 0, true)"), tasklet);
	}

	private static final String ARITH_PROGRAM = String.join("\n",
			"       IDENTIFICATION DIVISION.",
			"       PROGRAM-ID. ARITHDIV.",
			"       DATA DIVISION.",
			"       WORKING-STORAGE SECTION.",
			"       01  A                   PIC 9(5) VALUE 100.",
			"       01  R2                  PIC S9(5)V99.",
			"       PROCEDURE DIVISION.",
			"       0000-MAIN.",
			"           DIVIDE 7 INTO A",
			"           COMPUTE R2 = 2 ** 3 ** 2",
			"           GOBACK.",
			"");

	@Test
	void divideIntoDividesTheTargetAndPowerIsRightAssociative() throws Exception {
		Path project = temp.resolve("project10");
		Files.createDirectories(project);
		Files.write(project.resolve("arithdiv.cob"), ARITH_PROGRAM.getBytes(StandardCharsets.US_ASCII));
		DocumentContext report = ConverterRun.convert(project, temp);
		assertEquals(Integer.valueOf(1), report.read("$.converted", Integer.class),
				String.valueOf((Object) report.read("$.failures", Object.class)));
		String tasklet = GeneratedJava.read(temp, "ArithdivTasklet.java");
		// DIVIDE 7 INTO A is A / 7 (it was (7 / A) / 7).
		assertTrue(tasklet.contains("_Math.divide(java.math.BigDecimal.valueOf(model.getA()), java.math.BigDecimal.valueOf(7))")
				|| tasklet.contains("_Math.divide(model.getA(),7)"), tasklet);
		// 2 ** 3 ** 2 is 2 ** (3 ** 2).
		assertTrue(tasklet.contains("Math.pow(2,Math.pow(3,2))"), tasklet);
	}

	private static int count(String text, String part) {
		int n = 0;
		for (int at = text.indexOf(part); at >= 0; at = text.indexOf(part, at + part.length()))
			n++;
		return n;
	}
}
