package com.res.cobol;

import java.io.File;
import java.io.IOException;
import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.Path;
import java.nio.file.Paths;
import java.util.ArrayList;
import java.util.List;
import java.util.Locale;
import java.util.Map;

import com.res.common.CobolTranslationException;
import com.res.common.RESConfig;

/**
 * Converts a whole COBOL project. Pass 1 ({@link ProjectIndex}) indexes programs, copybooks and
 * calls; pass 2 translates each program on its own. A program that cannot be translated is
 * recorded and replaced by a stub that fails with the reason when it is run, so one broken
 * program never stops the rest. The outcome is written to conversion_report.json and .md.
 */
public class ProjectConverter {

	/** What happened to one program. */
	static class Outcome {
		String programId;
		String file;
		boolean success;
		boolean subprogram;
		int javaFiles;
		String message;
		int line = -1;
		String programType = "BATCH";
		String generationStatus = "FAILED";
		List<com.res.cobol.cics.CicsCommand> cicsCommands = new ArrayList<com.res.cobol.cics.CicsCommand>();
		List<String> unsupportedOperations = new ArrayList<String>();
		List<String> partialOperations = new ArrayList<String>();
		double capabilityCoverage = 1.0;
		boolean readyToRunEligible = false;
	}

	private final Main main;
	private final Path projectRoot;
	private final Path outputDir;
	private final String basePackage;
	private final boolean scaffold;
	private final boolean verifyBuild;
	/** Legacy selectors match a PROGRAM-ID or filename case-insensitively. */
	private java.util.Set<String> only = new java.util.HashSet<String>();
	/** Relative source paths match exactly and preserve the queued source identity. */
	private final java.util.Set<String> onlyFiles = new java.util.HashSet<String>();

	ProjectConverter(Main main, String projectRoot, String outputDir, String basePackage, boolean scaffold,
			boolean verifyBuild) {
		this.main = main;
		this.projectRoot = Paths.get(projectRoot).toAbsolutePath().normalize();
		this.outputDir = outputDir == null || outputDir.trim().isEmpty() ? null
				: Paths.get(outputDir.trim()).toAbsolutePath().normalize();
		this.basePackage = basePackage;
		this.scaffold = scaffold;
		this.verifyBuild = verifyBuild;
	}

	/**
	 * Restricts pass 2 to the named programs. The whole project is still indexed, so copybooks and
	 * called programs resolve exactly as in a full run; only the translation is skipped for the rest.
	 */
	void setOnly(java.util.Collection<String> names) {
		only = new java.util.HashSet<String>();
		onlyFiles.clear();
		for (String name : names) {
			if (name == null || name.trim().isEmpty())
				continue;
			String selector = name.trim().replace('\\', '/');
			if (selector.contains("/"))
				onlyFiles.add(selector);
			else
				only.add(selector.toLowerCase(Locale.ROOT));
		}
	}

	private boolean selected(ProjectIndex.ProgramInfo info) {
		if (only.isEmpty() && onlyFiles.isEmpty())
			return true;
		String file = info.file.getFileName().toString().toLowerCase(Locale.ROOT);
		int dot = file.lastIndexOf('.');
		return onlyFiles.contains(sourceFile(info)) || only.contains(info.programId.toLowerCase(Locale.ROOT)) || only.contains(file)
				|| (dot > 0 && only.contains(file.substring(0, dot)));
	}

	private String sourceFile(ProjectIndex.ProgramInfo info) {
		return sourceRoot.relativize(info.file.toAbsolutePath().normalize()).toString().replace('\\', '/');
	}

	private static final int PREPARED_CACHE_MAX_ENTRIES = 8;
	private static final long PREPARED_CACHE_TTL_MS = 5L * 60_000L;

	private static final class PreparedProject {
		final Path workRoot;
		final ProjectIndex index;
		final Map<String, String> hoists;
		final boolean needsSupport;
		final Map<String, Integer> normalizationChanges;
		final List<String> systemCopybooks;
		final java.util.Set<String> encodingNotes;
		final long expiresAt;

		PreparedProject(
				Path workRoot,
				ProjectIndex index,
				Map<String, String> hoists,
				boolean needsSupport,
				Map<String, Integer> normalizationChanges,
				List<String> systemCopybooks,
				java.util.Set<String> encodingNotes,
				long expiresAt) {
			this.workRoot = workRoot;
			this.index = index;
			this.hoists = hoists;
			this.needsSupport = needsSupport;
			this.normalizationChanges = normalizationChanges;
			this.systemCopybooks = systemCopybooks;
			this.encodingNotes = encodingNotes;
			this.expiresAt = expiresAt;
		}
	}

	private static final Map<String, PreparedProject> PREPARED_CACHE = java.util.Collections.synchronizedMap(
			new java.util.LinkedHashMap<String, PreparedProject>(16, 0.75f, true) {
				@Override
				protected boolean removeEldestEntry(Map.Entry<String, PreparedProject> eldest) {
					if (size() > PREPARED_CACHE_MAX_ENTRIES) {
						deleteQuietly(eldest.getValue().workRoot);
						return true;
					}
					return false;
				}
			});

	static {
		Runtime.getRuntime().addShutdownHook(new Thread(new Runnable() {
			@Override
			public void run() {
				synchronized (PREPARED_CACHE) {
					for (PreparedProject entry : PREPARED_CACHE.values()) {
						deleteQuietly(entry.workRoot);
					}
					PREPARED_CACHE.clear();
				}
			}
		}, "alsm-prepared-cache-cleanup"));
	}

	private static String computeSourceFingerprint(Path root, java.nio.charset.Charset explicit, boolean fixedFormat)
			throws IOException {
		final java.security.MessageDigest md;
		try {
			md = java.security.MessageDigest.getInstance("SHA-256");
		} catch (java.security.NoSuchAlgorithmException e) {
			throw new IllegalStateException("SHA-256 unavailable", e);
		}
		md.update((explicit != null ? explicit.name() : "auto").getBytes(StandardCharsets.UTF_8));
		md.update((byte) (fixedFormat ? 1 : 0));
		final List<Path> files = new ArrayList<Path>();
		Files.walkFileTree(root, new java.nio.file.SimpleFileVisitor<Path>() {
			@Override
			public java.nio.file.FileVisitResult preVisitDirectory(Path dir, java.nio.file.attribute.BasicFileAttributes a) {
				String name = dir.getFileName() == null ? "" : dir.getFileName().toString();
				if (!dir.equals(root) && (name.equals(".git") || name.equals("target") || name.equals("node_modules")))
					return java.nio.file.FileVisitResult.SKIP_SUBTREE;
				return java.nio.file.FileVisitResult.CONTINUE;
			}

			@Override
			public java.nio.file.FileVisitResult visitFile(Path file, java.nio.file.attribute.BasicFileAttributes a) {
				String name = file.getFileName().toString();
				int dot = name.lastIndexOf('.');
				String ext = dot < 0 ? "" : name.substring(dot + 1).toLowerCase(Locale.ROOT);
				if (ProjectIndex.PROGRAM_EXTENSIONS.contains(ext) || ProjectIndex.COPYBOOK_EXTENSIONS.contains(ext)
						|| (dot < 0 && a.size() < 1024 * 1024)) {
					files.add(file);
				}
				return java.nio.file.FileVisitResult.CONTINUE;
			}
		});
		java.util.Collections.sort(files);
		for (Path file : files) {
			String rel = root.relativize(file).toString().replace('\\', '/');
			md.update(rel.getBytes(StandardCharsets.UTF_8));
			md.update((byte) 0);
			md.update(Files.readAllBytes(file));
			md.update((byte) 0);
		}
		byte[] digest = md.digest();
		StringBuilder hex = new StringBuilder(digest.length * 2);
		for (byte b : digest) {
			hex.append(Character.forDigit((b >> 4) & 0xF, 16));
			hex.append(Character.forDigit(b & 0xF, 16));
		}
		return hex.toString();
	}

	private static PreparedProject getCachedPrepared(String key) {
		long now = System.currentTimeMillis();
		synchronized (PREPARED_CACHE) {
			java.util.Iterator<Map.Entry<String, PreparedProject>> it = PREPARED_CACHE.entrySet().iterator();
			while (it.hasNext()) {
				Map.Entry<String, PreparedProject> e = it.next();
				if (e.getValue().expiresAt <= now) {
					deleteQuietly(e.getValue().workRoot);
					it.remove();
				}
			}
			return PREPARED_CACHE.get(key);
		}
	}

	/** Returns 0 when the run completed (even if some programs failed), 1 when it could not start. */
	int run() throws IOException {
		if (!Files.isDirectory(projectRoot))
			throw new CobolTranslationException("Project folder not found: " + projectRoot);
		if (outputDir == null)
			throw new CobolTranslationException("-odir <output folder> is required with -project");

		if (WarmServer.isActive()) {
			String cacheKey = computeSourceFingerprint(
					projectRoot,
					Main.getExplicitCharset(),
					RESConfig.getInstance().isFixedFormat());
			PreparedProject cached = getCachedPrepared(cacheKey);
			if (cached != null && Files.isDirectory(cached.workRoot)) {
				return runWithPrepared(cached);
			}
			Path sourceRoot = Files.createTempDirectory("alsm-project-");
			boolean cachedOk = false;
			try {
				PreparedProject prepared = prepareProject(sourceRoot);
				PREPARED_CACHE.put(cacheKey, prepared);
				cachedOk = true;
				return runWithPrepared(prepared);
			} finally {
				if (!cachedOk) {
					long cleanupStart = System.nanoTime();
					deleteQuietly(sourceRoot);
					timing("javaCleanup", cleanupStart);
				}
			}
		}

		// The sources are converted from a normalized copy (CICS blocks rewritten, see
		// CicsNormalizer); the project folder itself is never modified.
		Path sourceRoot = Files.createTempDirectory("alsm-project-");
		try {
			return run(sourceRoot);
		} finally {
			long cleanupStart = System.nanoTime();
			deleteQuietly(sourceRoot);
			timing("javaCleanup", cleanupStart);
		}
	}

	private static void timing(String phase, long start) {
		if ("true".equals(System.getenv("ALSM_PERFORMANCE_LOG")))
			System.out.println("ALSM_PERF " + phase + " " + (System.nanoTime() - start) / 1_000_000.0);
	}

	/** Copies the COBOL files of the project into workRoot, normalizing each one. */
	private int normalizeInto(Path workRoot) throws IOException {
		// Without -encoding each file is decoded as UTF-8 or, failing that, MS932, and the copy is
		// written as UTF-8 so every later reader sees the same text.
		final java.nio.charset.Charset explicit = Main.getExplicitCharset();
		final java.nio.charset.Charset cs = explicit != null ? explicit : StandardCharsets.UTF_8;
		final int[] rewritten = { 0 };
		Files.walkFileTree(projectRoot, new java.nio.file.SimpleFileVisitor<Path>() {
			@Override
			public java.nio.file.FileVisitResult preVisitDirectory(Path dir, java.nio.file.attribute.BasicFileAttributes a) {
				String name = dir.getFileName() == null ? "" : dir.getFileName().toString();
				if (!dir.equals(projectRoot) && (name.equals(".git") || name.equals("target") || name.equals("node_modules")))
					return java.nio.file.FileVisitResult.SKIP_SUBTREE;
				return java.nio.file.FileVisitResult.CONTINUE;
			}

			@Override
			public java.nio.file.FileVisitResult visitFile(Path file, java.nio.file.attribute.BasicFileAttributes a)
					throws IOException {
				Path target = workRoot.resolve(projectRoot.relativize(file).toString());
				Files.createDirectories(target.getParent());
				String name = file.getFileName().toString();
				int dot = name.lastIndexOf('.');
				String ext = dot < 0 ? "" : name.substring(dot + 1).toLowerCase(Locale.ROOT);
				if (ProjectIndex.PROGRAM_EXTENSIONS.contains(ext) || ProjectIndex.COPYBOOK_EXTENSIONS.contains(ext)) {
					SourceEncoding.Decoded decoded = SourceEncoding.decode(Files.readAllBytes(file), explicit);
					if (decoded.fellBack) {
						String note = SourceEncoding.warning(projectRoot.relativize(file).toString().replace('\\', '/'));
						if (encodingNotes.add(note))
							System.out.println("  warning: " + note);
					}
					for (String note : SourceEncoding.undecodable(decoded,
							projectRoot.relativize(file).toString().replace('\\', '/')))
						if (encodingNotes.add(note))
							System.out.println("  warning: " + note);
					// >>SOURCE FORMAT FREE: the scanner reads fixed format only, so the file is rewritten first.
					FreeFormat.Result fixed = FreeFormat.toFixed(decoded.text,
							!com.res.common.RESConfig.getInstance().isFixedFormat());
					String text = fixed.source;
					CicsNormalizer.Result result = CicsNormalizer.normalize(text);
					if (fixed.changedLines > 0)
						result.changes.add(new CicsNormalizer.Change("FREE_FORMAT_REWRITTEN", 0,
								"free-format source written as fixed format (" + fixed.changedLines + " lines)"));
					hoists.putAll(result.hoists);
					needsSupport |= result.needsSupportCopybook;
					if (!result.changes.isEmpty()) {
						rewritten[0]++;
						normalizationChanges.put(projectRoot.relativize(file).toString().replace('\\', '/'),
								result.changes.size());
					}
					Files.write(target, result.source.getBytes(cs));
				} else if (dot < 0 && a.size() < 1024 * 1024) {
					// An extensionless file may be a copybook in an include folder.
					Files.copy(file, target, java.nio.file.StandardCopyOption.REPLACE_EXISTING);
				}
				return java.nio.file.FileVisitResult.CONTINUE;
			}
		});
		return rewritten[0];
	}

	private final Map<String, String> hoists = new java.util.TreeMap<String, String>();
	private boolean needsSupport;
	private final Map<String, Integer> normalizationChanges = new java.util.TreeMap<String, Integer>();
	private final List<String> systemCopybooks = new ArrayList<String>();
	/** Files read as MS932 because they are not valid UTF-8 (no -encoding); part of the report's warnings. */
	private final java.util.Set<String> encodingNotes = new java.util.LinkedHashSet<String>();
	private Path sourceRoot;

	private PreparedProject prepareProject(Path workRoot) throws IOException {
		this.sourceRoot = workRoot;
		long phaseStart = System.nanoTime();
		int rewritten = normalizeInto(workRoot);
		timing("javaNormalize", phaseStart);
		System.out.println("Normalized " + rewritten + " file(s) (CICS blocks, separators, empty sentences)");

		System.out.println("Pass 1: indexing " + projectRoot);
		phaseStart = System.nanoTime();
		ProjectIndex index = ProjectIndex.scan(workRoot, Main.getExplicitCharset());
		// Stand-ins for system copybooks a project never ships (CICS, DB2); a real one wins.
		Path systemDir = workRoot.resolve(".alsm-system-copybooks");
		Files.createDirectories(systemDir);
		for (Map.Entry<String, String> stub : CicsNormalizer.systemStubs(hoists, needsSupport).entrySet()) {
			if (index.hasCopybook(stub.getKey()))
				continue;
			Path file = systemDir.resolve(stub.getKey() + ".cpy");
			Files.write(file, stub.getValue().getBytes(Main.getSourceCharset()));
			index.addSystemCopybook(stub.getKey(), file);
			index.addSystemCopybook(stub.getKey() + ".cpy", file);
			systemCopybooks.add(stub.getKey());
		}
		timing("javaIndex", phaseStart);
		return new PreparedProject(
				workRoot,
				index,
				new java.util.TreeMap<String, String>(hoists),
				needsSupport,
				new java.util.TreeMap<String, Integer>(normalizationChanges),
				new ArrayList<String>(systemCopybooks),
				new java.util.LinkedHashSet<String>(encodingNotes),
				System.currentTimeMillis() + PREPARED_CACHE_TTL_MS);
	}

	private int runWithPrepared(PreparedProject prepared) throws IOException {
		this.sourceRoot = prepared.workRoot;
		this.hoists.clear();
		this.hoists.putAll(prepared.hoists);
		this.needsSupport = prepared.needsSupport;
		this.normalizationChanges.clear();
		this.normalizationChanges.putAll(prepared.normalizationChanges);
		this.systemCopybooks.clear();
		this.systemCopybooks.addAll(prepared.systemCopybooks);
		this.encodingNotes.clear();
		this.encodingNotes.addAll(prepared.encodingNotes);
		return runPass2(prepared.index);
	}

	private int run(Path workRoot) throws IOException {
		PreparedProject prepared = prepareProject(workRoot);
		return runPass2(prepared.index);
	}

	private int runPass2(ProjectIndex index) throws IOException {
		Main.setProjectIndex(index);
		System.out.println("  " + index.getProgramFiles().size() + " program file(s), " + index.getCopybookFiles().size()
				+ " copybook(s), " + index.getPrograms().size() + " PROGRAM-ID(s)");
		for (String warning : index.getWarnings())
			System.out.println("  warning: " + warning);

		RESConfig config = RESConfig.getInstance();
		String programPackage = basePackage + ".jobs";
		config.setProgramPackage(programPackage);
		config.setDataPackage(programPackage);
		config.setOverwriteJavaFiles(true);

		Path javaRoot = outputDir.resolve("src").resolve("main").resolve("java");
		Files.createDirectories(javaRoot);

		System.out.println("Pass 2: translating");
		long phaseStart = System.nanoTime();
		List<ProjectIndex.ProgramInfo> selected = new ArrayList<ProjectIndex.ProgramInfo>();
		Map<String, Integer> folderCounts = new java.util.HashMap<String, Integer>();
		for (ProjectIndex.ProgramInfo info : index.getPrograms().values()) {
			if (selected(info)) {
				selected.add(info);
				folderCounts.merge(folderName(info.programId), 1, Integer::sum);
			}
		}
		List<Outcome> outcomes = new ArrayList<Outcome>();
		for (ProjectIndex.ProgramInfo info : selected) {
			String folder = folderName(info.programId);
			if (folderCounts.get(folder) > 1) {
				Outcome collision = new Outcome();
				collision.programId = info.programId;
				collision.file = sourceFile(info);
				collision.message = "Programs selected for this run share Java output folder: " + folder;
				outcomes.add(collision);
			} else {
				outcomes.add(translate(info, javaRoot, programPackage));
			}
		}
		if (!only.isEmpty() && onlyFiles.isEmpty() && outcomes.isEmpty())
			throw new CobolTranslationException("No program of the project matches -only " + only);
		timing("translate", phaseStart);

		if (scaffold) {
			phaseStart = System.nanoTime();
			writeScaffold(outcomes);
			timing("scaffold", phaseStart);
			if (verifyBuild && verifyBuild(index, outcomes, javaRoot, programPackage))
				writeScaffold(outcomes);// the default job may have become a stub
		}
		int ok = 0;
		for (Outcome outcome : outcomes)
			if (outcome.success)
				ok++;
		phaseStart = System.nanoTime();
		List<String> warnings = warnings(index);
		writeReport(outputDir, index, outcomes, warnings);
		if (!onlyFiles.isEmpty()) {
			for (Outcome outcome : outcomes) {
				if (!outcome.success)
					continue;
				Path reportDir = outputDir.resolve("program-reports").resolve(folderName(outcome.programId));
				Files.createDirectories(reportDir);
				writeReport(reportDir, index, java.util.Collections.singletonList(outcome), warnings);
			}
		}
		timing("report", phaseStart);
		System.out.println("Converted " + ok + " of " + outcomes.size() + " program(s). Report: "
				+ outputDir.resolve("conversion_report.md"));
		if (scaffold)
			System.out.println("Maven project written to " + outputDir + " - build it with: mvn clean package -DskipTests");
		return 0;
	}

	private void writeScaffold(List<Outcome> outcomes) throws IOException {
		List<String> jobs = new ArrayList<String>();
		String defaultJob = null;
		for (Outcome outcome : outcomes) {
			jobs.add(className(outcome.programId));
			if (defaultJob == null && outcome.success && !outcome.subprogram)
				defaultJob = className(outcome.programId);
		}
		String projectName = projectRoot.getFileName() == null ? "cobol-project" : projectRoot.getFileName().toString();
		ProjectScaffold.write(outputDir, projectName, basePackage, jobs, defaultJob);
	}

	/**
	 * Compiles the written Maven project and replaces each program whose generated Java does not
	 * compile with a stub, until the project compiles (a few rounds at most: one broken program
	 * can hide errors of another). Returns true when a program was stubbed. Without Maven on the
	 * PATH the check is skipped with a note.
	 */
	private boolean verifyBuild(ProjectIndex index, List<Outcome> outcomes, Path javaRoot, String programPackage) {
		boolean windows = System.getProperty("os.name", "").toLowerCase(Locale.ROOT).contains("win");
		String packagePath = programPackage.replace('.', '/') + "/";
		java.util.regex.Pattern error = java.util.regex.Pattern.compile(
				"\\[ERROR\\].*?" + java.util.regex.Pattern.quote(packagePath) + "([a-z0-9_]+)/[\\w$]+\\.java:\\[\\d+,\\d+\\]\\s*(.*)");
		boolean changed = false;
		for (int round = 1; round <= 5; round++) {
			System.out.println("Build check " + round + ": mvn compile");
			List<String> output = new ArrayList<String>();
			int code;
			try {
				ProcessBuilder pb = new ProcessBuilder(windows ? "mvn.cmd" : "mvn", "-B", "-q", "clean", "compile")
						.directory(outputDir.toFile()).redirectErrorStream(true);
				Process process = pb.start();
				try (java.io.BufferedReader reader = new java.io.BufferedReader(
						new java.io.InputStreamReader(process.getInputStream(), StandardCharsets.UTF_8))) {
					String line;
					while ((line = reader.readLine()) != null)
						output.add(line);
				}
				code = process.waitFor();
			} catch (IOException e) {
				System.out.println("  skipped: Maven (mvn) was not found on the PATH");
				return changed;
			} catch (InterruptedException e) {
				Thread.currentThread().interrupt();
				return changed;
			}
			if (code == 0) {
				System.out.println("  BUILD SUCCESS");
				return changed;
			}
			Map<String, String> broken = new java.util.LinkedHashMap<String, String>();
			for (String line : output) {
				java.util.regex.Matcher m = error.matcher(line.replace('\\', '/'));
				if (m.find() && !broken.containsKey(m.group(1)))
					broken.put(m.group(1), m.group(2).trim());
			}
			if (broken.isEmpty()) {
				System.out.println("  the build failed outside the converted programs:");
				for (int i = 0; i < output.size() && i < 30; i++)
					System.out.println("  " + output.get(i));
				return changed;
			}
			for (Outcome outcome : outcomes) {
				String folder = folderName(outcome.programId);
				if (!broken.containsKey(folder))
					continue;
				ProjectIndex.ProgramInfo info = index.getPrograms().get(outcome.programId);
				if (info == null)
					for (ProjectIndex.ProgramInfo candidate : index.getPrograms().values())
						if (candidate.programId.equals(outcome.programId))
							info = candidate;
				if (info == null)
					continue;
				Path programDir = javaRoot.resolve(programPackage.replace('.', File.separatorChar)).resolve(folder);
				fail(outcome, programDir, programPackage, info,
						"the generated Java does not compile: " + broken.get(folder), -1);
				changed = true;
			}
		}
		System.out.println("  the build still fails after 5 rounds; see mvn compile in " + outputDir);
		return changed;
	}

	private static String folderName(String programId) {
		return programId.toLowerCase(Locale.ROOT).replaceAll("[^a-z0-9_]", "");
	}

	/**
	 * A program that includes a copybook the project does not have usually fails on an item of
	 * it ("Unknown Symbol : DCLTMF"); the report says which copybook is missing.
	 */
	private static String withMissingCopybooks(String message) {
		java.util.Set<String> missing = Main.getMissingCopybooks();
		return missing.isEmpty() ? message : message + " (copybook not found: " + String.join(", ", missing) + ")";
	}

	private static final java.util.regex.Pattern SET_ADDRESS = java.util.regex.Pattern
			.compile("(?i)\\bSET\\s+ADDRESS\\s+OF\\b");

	/**
	 * The reason for a statement the parser rejects because the converter has no Java for it, said
	 * in COBOL terms instead of the parser's "Encountered ..."; null for any other parse error. The
	 * parser's line numbers count copybook lines, so the statement is looked for in the source: a
	 * parse error at a SET in a program that uses SET ADDRESS OF outside a comment.
	 */
	static String unsupportedAt(Path source, String message) {
		if (message == null || !message.contains("Encountered") || !message.contains("\"SET \""))
			return null;
		try {
			boolean found = false;
			for (String line : Files.readAllLines(source, StandardCharsets.ISO_8859_1)) {
				boolean comment = line.length() > 6 && (line.charAt(6) == '*' || line.charAt(6) == '/');
				if (!comment && SET_ADDRESS.matcher(line).find()) {
					found = true;
					break;
				}
			}
			if (!found)
				return null;
		} catch (IOException e) {
			return null;
		}
		return "SET ADDRESS OF is not supported: it points a LINKAGE item at storage outside the program"
				+ " (a pointer or an operating-system control block such as the TIOT), which has no Java"
				+ " equivalent; rewrite or remove that part of the program";
	}

	private Outcome translate(ProjectIndex.ProgramInfo info, Path javaRoot, String programPackage) {
		Outcome outcome = new Outcome();
		outcome.programId = info.programId;
		// Paths in the report are the project's own: the normalized copy keeps the same layout.
		outcome.file = sourceFile(info);
		outcome.subprogram = info.isSubprogram();
		Path programDir = javaRoot.resolve(programPackage.replace('.', File.separatorChar)).resolve(folderName(info.programId));
		System.out.println("  " + info.programId + " (" + outcome.file + ")");
		try {
			com.res.cobol.cics.CicsCommandRegistry.beginProgram();
			deleteQuietly(programDir);
			Files.createDirectories(programDir);
			// The translator writes into whatever output directory is set when a class file is opened.
			RESConfig.getInstance().setOutputDir(programDir.toString() + File.separator);
			main.translateProgram(info.file.toFile());
			if (onlyFiles.contains(outcome.file) && !Main.getMissingCopybooks().isEmpty())
				throw new CobolTranslationException("Unresolved COPY statement", info.file.toString(), -1);
			completeOutput(programDir, info);
			outcome.javaFiles = countJava(programDir);
			if (outcome.javaFiles == 0)
				throw new CobolTranslationException("No Java files were generated", info.file.toString(), -1);
			outcome.success = true;
			populateCicsTelemetry(outcome, info);
		} catch (CobolTranslationException e) {
			// A wrapped Java exception is a translator bug; its trace says where.
			if (e.getCause() != null && !(e.getCause() instanceof com.res.cobol.parser.ParseException))
				e.getCause().printStackTrace();
			// A parse error can arrive without its ParseException (collected errors carry only the text).
			String reason = unsupportedAt(info.file, e.getMessage());
			fail(outcome, programDir, programPackage, info,
					reason != null ? reason : withMissingCopybooks(e.getMessage()), e.getLine());
		} catch (Throwable t) {
			// A translator bug (null pointer, stack overflow) is one program's failure, not the project's.
			// The trace goes to stderr: it points at the translator, not at the COBOL.
			t.printStackTrace();
			fail(outcome, programDir, programPackage, info,
					withMissingCopybooks(t.getClass().getSimpleName() + ": " + t.getMessage()), -1);
		} finally {
			com.res.cobol.cics.CicsCommandRegistry.clearCurrentProgram();
			RESConfig.getInstance().setOutputDir("");
		}
		return outcome;
	}

	private void fail(Outcome outcome, Path programDir, String programPackage, ProjectIndex.ProgramInfo info,
			String message, int line) {
		outcome.success = false;
		outcome.message = message == null ? "unknown error" : message;
		outcome.line = line;
		System.out.println("    FAILED: " + outcome.message + (line > 0 ? " (line " + line + ")" : ""));
		try {
			deleteQuietly(programDir);
			Files.createDirectories(programDir);
			writeStub(programDir, programPackage, info, outcome);
			outcome.javaFiles = countJava(programDir);
		} catch (IOException e) {
			outcome.message += " (stub not written: " + e.getMessage() + ")";
		}
	}

	private static final java.util.regex.Pattern MODEL_FIELD = java.util.regex.Pattern
			.compile("private\\s+(\\w+Model)\\s+model\\s*;");
	private static final java.util.regex.Pattern PACKAGE = java.util.regex.Pattern
			.compile("(?m)^\\s*package\\s+([\\w.]+)\\s*;");

	/**
	 * A translation that stopped part-way can leave a Job without its Tasklet; that program has not
	 * been converted. A program without WORKING-STORAGE has no Model although its Tasklet still
	 * injects one, so an empty Model is supplied.
	 */
	private static void completeOutput(Path programDir, ProjectIndex.ProgramInfo info) throws IOException {
		Path job = null;
		Path tasklet = null;
		try (java.util.stream.Stream<Path> files = Files.list(programDir)) {
			for (Path p : (Iterable<Path>) files::iterator) {
				String name = p.getFileName().toString();
				if (name.endsWith("Job.java"))
					job = p;
				else if (name.endsWith("Tasklet.java"))
					tasklet = p;
			}
		}
		if (tasklet == null || job == null)
			throw new CobolTranslationException("Incomplete output: " + (tasklet == null ? "no Tasklet" : "no Job")
					+ " was generated", info.file.toString(), -1);
		String source = new String(Files.readAllBytes(tasklet), StandardCharsets.UTF_8);
		java.util.regex.Matcher model = MODEL_FIELD.matcher(source);
		if (model.find() && !Files.exists(programDir.resolve(model.group(1) + ".java"))) {
			java.util.regex.Matcher pkg = PACKAGE.matcher(source);
			String generated = (pkg.find() ? "package " + pkg.group(1) + ";\n\n" : "")
					+ "import java.math.BigDecimal;\n\n"
					+ "import org.springframework.stereotype.Component;\n\n"
					+ "import lombok.Getter;\nimport lombok.Setter;\n\n"
					+ "/**\n * Data of " + info.programId + ". The translator only writes a Model for programs that\n"
					+ " * declare a group; this one has only elementary 01/77 items, listed here.\n */\n"
					+ "@Component\n@Getter\n@Setter\npublic class " + model.group(1) + " {\n"
					+ elementaryFields(info.file) + "}\n";
			Files.write(programDir.resolve(model.group(1) + ".java"), generated.getBytes(StandardCharsets.UTF_8));
		}
	}

	private static final java.util.regex.Pattern ELEMENTARY = java.util.regex.Pattern.compile(
			"(?i)^\\s*(01|77)\\s+([A-Z0-9][A-Z0-9-]*)\\s+PIC(?:TURE)?\\s+(?:IS\\s+)?(\\S+?)\\.?(\\s.*)?$");
	private static final java.util.regex.Pattern VALUE = java.util.regex.Pattern
			.compile("(?i)\\bVALUE\\s+(?:IS\\s+)?('[^']*'|\"[^\"]*\"|[+-]?\\d+(?:\\.\\d+)?|ZEROS?|ZEROES|SPACES?)");

	/** Lombok fields for the 01/77 elementary items of WORKING-STORAGE and LINKAGE. */
	private static String elementaryFields(Path cobol) throws IOException {
		StringBuilder fields = new StringBuilder();
		boolean inData = false;
		for (String raw : SourceEncoding.lines(cobol, Main.getExplicitCharset())) {
			if (raw.length() > 6 && (raw.charAt(6) == '*' || raw.charAt(6) == '/'))
				continue;
			String line = raw.length() > 72 ? raw.substring(0, 72) : raw;
			line = line.length() > 7 ? line.substring(7) : "";
			String upper = line.trim().toUpperCase(Locale.ROOT);
			if (upper.startsWith("FILE SECTION") || upper.startsWith("WORKING-STORAGE SECTION")
					|| upper.startsWith("LINKAGE SECTION") || upper.startsWith("LOCAL-STORAGE SECTION"))
				inData = true;
			else if (upper.startsWith("PROCEDURE DIVISION"))
				break;
			if (!inData)
				continue;
			java.util.regex.Matcher m = ELEMENTARY.matcher(line);
			if (!m.matches())
				continue;
			String pic = m.group(3).toUpperCase(Locale.ROOT);
			String type;
			if (pic.contains("X") || pic.contains("A"))
				type = "String";
			else if (pic.contains("V") || pic.contains("."))
				type = "BigDecimal";
			else
				type = digits(pic) > 9 ? "long" : "int";
			String name = javaName(m.group(2));
			String init = "";
			java.util.regex.Matcher v = VALUE.matcher(m.group(4) == null ? "" : m.group(4));
			if (v.find()) {
				String value = v.group(1);
				String upperValue = value.toUpperCase(Locale.ROOT);
				if (type.equals("String"))
					init = upperValue.startsWith("SPACE") ? " = \" \""
							: value.startsWith("'") || value.startsWith("\"")
									? " = \"" + value.substring(1, value.length() - 1).replace("\\", "\\\\").replace("\"", "\\\"") + "\""
									: "";
				else if (upperValue.startsWith("ZERO"))
					init = type.equals("BigDecimal") ? " = BigDecimal.ZERO" : " = 0";
				else if (value.matches("[+-]?\\d+(\\.\\d+)?"))
					init = type.equals("BigDecimal") ? " = new BigDecimal(\"" + value + "\")"
							: " = " + value + (type.equals("long") ? "L" : "");
			} else if (type.equals("BigDecimal"))
				init = " = BigDecimal.ZERO";
			else if (type.equals("String"))
				init = " = \"\"";
			int textLength = type.equals("String") ? alphanumericLength(pic) : 0;
			if (textLength > 0)
				// PIC X(n) always holds n characters: spaces when there is no VALUE, padded when the VALUE is shorter.
				init = " = jp.co.alsm.config.CallSupport.alnum(" + (init.isEmpty() ? "\"\"" : init.substring(3)) + ", "
						+ textLength + ")";
			fields.append("\n  private ").append(type).append(' ').append(name).append(init).append(";\n");
			if (!type.equals("String"))
				fields.append(numericSetters(type, name, pictureDimensions(pic)));
			else
				fields.append(textSetters(name, textLength));
		}
		return fields.toString();
	}

	/** {integer digits, decimals, signed} of a plain numeric picture such as S9(5)V99, else null. */
	static int[] pictureDimensions(String pic) {
		String p = pic.toUpperCase(Locale.ROOT);
		if (!p.matches("S?(9(\\(\\d+\\))?)+(V(9(\\(\\d+\\))?)*)?"))
			return null;
		boolean signed = p.startsWith("S");
		int[] digits = { 0, 0 };
		int part = 0;
		java.util.regex.Matcher m = java.util.regex.Pattern.compile("V|9(?:\\((\\d+)\\))?").matcher(p);
		while (m.find()) {
			if (m.group().equals("V"))
				part = 1;
			else
				digits[part] += m.group(1) == null ? 1 : Integer.parseInt(m.group(1));
		}
		return new int[] { digits[0], digits[1], signed ? 1 : 0 };
	}

	/**
	 * ACCEPT into a PIC X item hands the setter a char, which Java would widen to int (or refuse for a
	 * String-only setter). Lombok writes no setter once one of that name exists, so both are written here.
	 */
	private static String textSetters(String name, int length) {
		String setter = "set" + Character.toUpperCase(name.charAt(0)) + name.substring(1);
		String fit = length > 0 ? "jp.co.alsm.config.CallSupport.alnum(%s, " + length + ")" : "%s";
		return "\n  public void " + setter + "(String value) {\n    this." + name + " = " + String.format(fit, "value")
				+ ";\n  }\n" + "\n  public void " + setter + "(char value) {\n    this." + name + " = "
				+ String.format(fit, "String.valueOf(value)") + ";\n  }\n";
	}

	/** Length of a plain PIC X / A picture such as X(30) or XX, else 0 (also 0 above 32768). */
	static int alphanumericLength(String pic) {
		String p = pic.toUpperCase(Locale.ROOT);
		if (!p.matches("[XA](\\(\\d+\\))?([XA](\\(\\d+\\))?)*"))
			return 0;
		int total = 0;
		java.util.regex.Matcher m = java.util.regex.Pattern.compile("[XA](?:\\((\\d+)\\))?").matcher(p);
		while (m.find())
			total += m.group(1) == null ? 1 : Integer.parseInt(m.group(1));
		return total <= 32768 ? total : 0;
	}

	/**
	 * COBOL moves text into numbers (MOVE PARM-VALUE TO WAIT-TIME), so a numeric item also takes a
	 * String and the other numeric types. Lombok writes no setter once one of that name exists, so
	 * all of them are written here.
	 */
	private static String numericSetters(String type, String name, int[] picture) {
		String setter = "set" + Character.toUpperCase(name.charAt(0)) + name.substring(1);
		// A MOVE keeps only what the picture holds: decimals are cut, high-order digits dropped, an unsigned item
		// loses its sign. picture is {integer digits, decimals, 1 if signed}, null when the picture is not plain.
		String fitted = picture == null ? "value" : "jp.co.alsm.config.CallSupport.fit(value, " + picture[0] + ", "
				+ picture[1] + ", " + (picture[2] == 1) + ", this." + name + ")";
		String fromDecimal = type.equals("int") ? fitted + ".intValue()" : type.equals("long") ? fitted + ".longValue()" : fitted;
		StringBuilder s = new StringBuilder();
		s.append("\n  public void ").append(setter).append("(BigDecimal value) {\n    this.").append(name).append(" = ")
				.append(fromDecimal).append(";\n  }\n");
		s.append("\n  public void ").append(setter).append("(String value) {\n    String text = value == null ? \"\" : value.trim();\n    ")
				.append(setter).append("(text.isEmpty() || !text.matches(\"[+-]?\\\\d*(\\\\.\\\\d+)?\") ? BigDecimal.ZERO : new BigDecimal(text));\n  }\n");
		s.append("\n  public void ").append(setter).append("(long value) {\n    ").append(setter)
				.append("(BigDecimal.valueOf(value));\n  }\n");
		s.append("\n  public void ").append(setter).append("(double value) {\n    ").append(setter)
				.append("(BigDecimal.valueOf(value));\n  }\n");
		return s.toString();
	}

	/** Number of digit positions in a numeric or numeric-edited picture: 9(8) is 8, S999V99 is 5, Z(12) is 12. */
	private static int digits(String pic) {
		int count = 0;
		java.util.regex.Matcher m = java.util.regex.Pattern.compile("[9Z*$]\\((\\d+)\\)|[9Z*$]").matcher(pic);
		while (m.find())
			count += m.group(1) == null ? 1 : Integer.parseInt(m.group(1));
		return count;
	}

	/** MVSWAIT-TIME -> mvswaitTime, the field name the translator's accessors use. */
	private static String javaName(String cobolName) {
		StringBuilder name = new StringBuilder();
		for (String part : cobolName.toLowerCase(Locale.ROOT).split("-")) {
			if (part.isEmpty())
				continue;
			name.append(name.length() == 0 ? part : Character.toUpperCase(part.charAt(0)) + part.substring(1));
		}
		return name.toString();
	}

	private static int countJava(Path dir) throws IOException {
		int[] count = { 0 };
		if (!Files.isDirectory(dir))
			return 0;
		try (java.util.stream.Stream<Path> walk = Files.walk(dir)) {
			walk.filter(p -> p.toString().endsWith(".java")).forEach(p -> count[0]++);
		}
		return count[0];
	}

	private static void deleteQuietly(Path dir) {
		if (!Files.isDirectory(dir))
			return;
		try (java.util.stream.Stream<Path> walk = Files.walk(dir)) {
			walk.sorted(java.util.Comparator.reverseOrder()).forEach(p -> p.toFile().delete());
		} catch (IOException ignored) {
			// leftovers are overwritten by the next write
		}
	}

	private static String className(String programId) {
		StringBuilder name = new StringBuilder();
		for (String part : programId.split("[^A-Za-z0-9]+"))
			if (!part.isEmpty())
				name.append(Character.toUpperCase(part.charAt(0))).append(part.substring(1).toLowerCase(Locale.ROOT));
		return name.length() == 0 ? "Program" : name.toString();
	}

	private static String javaString(String text) {
		return text.replace("\\", "\\\\").replace("\"", "\\\"").replace("\r", " ").replace("\n", " ");
	}

	/**
	 * A job, tasklet and model for a program that could not be translated. The job exists under the
	 * program's name, so callers and job lists still see it; running or CALLing it logs a warning
	 * with the reason and does nothing, so the rest of the project builds and runs.
	 */
	private void writeStub(Path programDir, String programPackage, ProjectIndex.ProgramInfo info, Outcome outcome)
			throws IOException {
		String cls = className(info.programId);
		String pkg = programPackage + "." + folderName(info.programId);
		String reason = javaString(outcome.message) + (outcome.line > 0 ? " (line " + outcome.line + ")" : "");
		String warning = "\"COBOL program " + info.programId + " was not converted, nothing was done: " + reason + "\"";
		String tasklet = "package " + pkg + ";\n\n"
				+ "import org.slf4j.Logger;\n"
				+ "import org.slf4j.LoggerFactory;\n"
				+ "import org.springframework.batch.core.StepContribution;\n"
				+ "import org.springframework.batch.core.scope.context.ChunkContext;\n"
				+ "import org.springframework.batch.core.step.tasklet.Tasklet;\n"
				+ "import org.springframework.batch.repeat.RepeatStatus;\n"
				+ "import org.springframework.stereotype.Component;\n\n"
				+ "/**\n * Stand-in for the COBOL program " + info.programId + ", which could not be converted.\n"
				+ " * Source: " + outcome.file + "\n * Reason: " + reason.replace("*/", "* /") + "\n */\n"
				+ "@Component\n"
				+ "public class " + cls + "Tasklet implements Tasklet {\n\n"
				+ "  private static final Logger LOG = LoggerFactory.getLogger(" + cls + "Tasklet.class);\n\n"
				+ "  @Override\n"
				+ "  public RepeatStatus execute(StepContribution contribution, ChunkContext chunkContext) {\n"
				+ "    LOG.warn(" + warning + ");\n"
				+ "    return RepeatStatus.FINISHED;\n"
				+ "  }\n\n"
				+ "  /** CALL entry point (see CallSupport): the arguments are left as they are. */\n"
				+ "  public void call__(Object[] arguments) {\n"
				+ "    LOG.warn(" + warning + ");\n"
				+ "  }\n"
				+ "}\n";
		String model = "package " + pkg + ";\n\n"
				+ "import java.util.HashMap;\n"
				+ "import java.util.Map;\n\n"
				+ "import org.springframework.stereotype.Component;\n\n"
				+ "/** Data of the unconverted program " + info.programId + ": any item by name, unset ones read as null. */\n"
				+ "@Component\n"
				+ "public class " + cls + "Model {\n\n"
				+ "  private final Map<String, Object> items = new HashMap<String, Object>();\n\n"
				+ "  public Object get(String name) {\n"
				+ "    return items.get(name);\n"
				+ "  }\n\n"
				+ "  public void set(String name, Object value) {\n"
				+ "    items.put(name, value);\n"
				+ "  }\n"
				+ "}\n";
		Files.write(programDir.resolve(cls + "Model.java"), model.getBytes(StandardCharsets.UTF_8));
		String job = "package " + pkg + ";\n\n"
				+ "import org.springframework.batch.core.Job;\n"
				+ "import org.springframework.batch.core.Step;\n"
				+ "import org.springframework.batch.core.configuration.annotation.JobBuilderFactory;\n"
				+ "import org.springframework.batch.core.configuration.annotation.StepBuilderFactory;\n"
				+ "import org.springframework.batch.core.launch.support.RunIdIncrementer;\n"
				+ "import org.springframework.beans.factory.annotation.Autowired;\n"
				+ "import org.springframework.context.annotation.Bean;\n"
				+ "import org.springframework.context.annotation.Configuration;\n\n"
				+ "@Configuration\n"
				+ "public class " + cls + "Job {\n\n"
				+ "  @Autowired\n  private JobBuilderFactory jobs;\n\n"
				+ "  @Autowired\n  private StepBuilderFactory steps;\n\n"
				+ "  @Bean(name = \"" + cls + "\")\n"
				+ "  public Job " + Character.toLowerCase(cls.charAt(0)) + cls.substring(1) + "(" + cls + "Tasklet tasklet) {\n"
				+ "    Step step = steps.get(\"" + cls + "Step\").tasklet(tasklet).build();\n"
				+ "    return jobs.get(\"" + cls + "\").incrementer(new RunIdIncrementer()).start(step).build();\n"
				+ "  }\n"
				+ "}\n";
		Files.write(programDir.resolve(cls + "Tasklet.java"), tasklet.getBytes(StandardCharsets.UTF_8));
		Files.write(programDir.resolve(cls + "Job.java"), job.getBytes(StandardCharsets.UTF_8));
	}

	// ------------------------------------------------------------------ report

	private static String json(String text) {
		if (text == null)
			return "null";
		StringBuilder out = new StringBuilder("\"");
		for (char c : text.toCharArray()) {
			switch (c) {
			case '"':
				out.append("\\\"");
				break;
			case '\\':
				out.append("\\\\");
				break;
			case '\n':
				out.append("\\n");
				break;
			case '\r':
				out.append("\\r");
				break;
			case '\t':
				out.append("\\t");
				break;
			default:
				if (c < 0x20)
					out.append(String.format("\\u%04x", (int) c));
				else
					out.append(c);
			}
		}
		return out.append('"').toString();
	}

	/** The index's warnings plus the files read as MS932; paths inside the work copy are shown as the project's own. */
	private List<String> warnings(ProjectIndex index) {
		for (String file : SourceEncoding.takeFallbacks()) {
			Path path = Paths.get(file);
			encodingNotes.add(SourceEncoding.warning(path.startsWith(sourceRoot)
					? sourceRoot.relativize(path).toString().replace('\\', '/') : file));
		}
		java.util.Set<String> all = new java.util.LinkedHashSet<String>(index.getWarnings());
		all.addAll(encodingNotes);
		return new ArrayList<String>(all);
	}

	private void writeReport(Path reportDir, ProjectIndex index, List<Outcome> outcomes, List<String> warnings)
			throws IOException {
		int ok = 0;
		for (Outcome o : outcomes)
			if (o.success)
				ok++;

		StringBuilder j = new StringBuilder("{\n");
		j.append("  \"projectRoot\": ").append(json(projectRoot.toString())).append(",\n");
		j.append("  \"basePackage\": ").append(json(basePackage)).append(",\n");
		j.append("  \"programFiles\": ").append(index.getProgramFiles().size()).append(",\n");
		j.append("  \"copybooks\": ").append(index.getCopybookFiles().size()).append(",\n");
		j.append("  \"systemCopybookStandIns\": [");
		for (int i = 0; i < systemCopybooks.size(); i++)
			j.append(i == 0 ? "" : ", ").append(json(systemCopybooks.get(i)));
		j.append("],\n");
		j.append("  \"normalizedFiles\": {");
		boolean firstChange = true;
		for (Map.Entry<String, Integer> c : normalizationChanges.entrySet()) {
			j.append(firstChange ? "" : ", ").append(json(c.getKey())).append(": ").append(c.getValue());
			firstChange = false;
		}
		j.append("},\n");
		j.append("  \"programs\": ").append(outcomes.size()).append(",\n");
		j.append("  \"converted\": ").append(ok).append(",\n");
		j.append("  \"failed\": ").append(outcomes.size() - ok).append(",\n");
		j.append("  \"succeeded\": [");
		boolean first = true;
		for (Outcome o : outcomes) {
			if (!o.success)
				continue;
			j.append(first ? "\n" : ",\n").append("    {\"programId\": ").append(json(o.programId)).append(", \"file\": ")
					.append(json(o.file)).append(", \"role\": ").append(json(o.subprogram ? "subprogram" : "main"))
					.append(", \"programType\": ").append(json(o.programType))
					.append(", \"generationStatus\": ").append(json(o.generationStatus))
					.append(", \"capabilityCoverage\": ").append(String.format(Locale.ROOT, "%.4f", o.capabilityCoverage))
					.append(", \"readyToRunEligible\": ").append(o.readyToRunEligible)
					.append(", \"cicsCommandCount\": ").append(o.cicsCommands.size())
					.append(", \"unsupportedOperations\": ").append(jsonList(o.unsupportedOperations))
					.append(", \"partialOperations\": ").append(jsonList(o.partialOperations))
					.append(", \"javaFiles\": ").append(o.javaFiles)
					.append(", \"outputDirectory\": ").append(json("src/main/java/" + basePackage.replace('.', '/')
							+ "/jobs/" + folderName(o.programId))).append("}");
			first = false;
		}
		j.append(first ? "],\n" : "\n  ],\n");
		j.append("  \"failures\": [");
		first = true;
		for (Outcome o : outcomes) {
			if (o.success)
				continue;
			j.append(first ? "\n" : ",\n").append("    {\"programId\": ").append(json(o.programId)).append(", \"file\": ")
					.append(json(o.file)).append(", \"line\": ").append(o.line).append(", \"reason\": ")
					.append(json(o.message)).append("}");
			first = false;
		}
		j.append(first ? "],\n" : "\n  ],\n");
		j.append("  \"unresolvedCalls\": [");
		first = true;
		for (String name : index.unresolvedCalls()) {
			j.append(first ? "" : ", ").append(json(name));
			first = false;
		}
		j.append("],\n");
		j.append("  \"warnings\": [");
		first = true;
		for (String w : warnings) {
			j.append(first ? "" : ", ").append(json(w));
			first = false;
		}
		j.append("]\n}\n");
		Files.write(reportDir.resolve("conversion_report.json"), j.toString().getBytes(StandardCharsets.UTF_8));

		StringBuilder m = new StringBuilder("# COBOL conversion report\n\n");
		m.append("- Project: `").append(projectRoot).append("`\n");
		m.append("- Program files scanned: ").append(index.getProgramFiles().size()).append("\n");
		m.append("- Copybooks indexed: ").append(index.getCopybookFiles().size()).append("\n");
		if (!systemCopybooks.isEmpty())
			m.append("- System copybooks supplied as stand-ins: ").append(String.join(", ", systemCopybooks)).append("\n");
		m.append("- Files normalized before parsing (CICS blocks, separators): ").append(normalizationChanges.size())
				.append("; the original statements stay as comments in the normalized source\n");
		m.append("- Converted completely: **").append(ok).append(" of ").append(outcomes.size()).append("**\n");
		boolean failuresHaveStubs = outcomes.stream().filter(o -> !o.success).allMatch(o -> o.javaFiles > 0);
		m.append(failuresHaveStubs ? "- Failed (a stub was written for each): " : "- Failed: ")
				.append(outcomes.size() - ok).append("\n\n");
		m.append("## Converted programs\n\n");
		if (ok == 0)
			m.append("None.\n");
		else {
			m.append("| Program | Role | Source | Java files |\n|---|---|---|---|\n");
			for (Outcome o : outcomes)
				if (o.success)
					m.append("| ").append(o.programId).append(" | ").append(o.subprogram ? "subprogram" : "main job")
							.append(" | ").append(o.file).append(" | ").append(o.javaFiles).append(" |\n");
		}
		m.append("\n## Failed programs\n\n");
		if (ok == outcomes.size())
			m.append("None.\n");
		else {
			m.append("| Program | Source | Line | Reason |\n|---|---|---|---|\n");
			for (Outcome o : outcomes)
				if (!o.success)
					m.append("| ").append(o.programId).append(" | ").append(o.file).append(" | ")
							.append(o.line > 0 ? String.valueOf(o.line) : "-").append(" | ")
							.append(o.message.replace("|", "\\|").replace("\n", " ")).append(" |\n");
		}
		if (!index.unresolvedCalls().isEmpty()) {
			m.append("\n## Called but not in the project\n\n");
			for (String name : index.unresolvedCalls())
				m.append("- ").append(name).append("\n");
		}
		if (!warnings.isEmpty()) {
			m.append("\n## Warnings\n\n");
			for (String w : warnings)
				m.append("- ").append(w).append("\n");
		}
		Files.write(reportDir.resolve("conversion_report.md"), m.toString().getBytes(StandardCharsets.UTF_8));
	}

	private static void populateCicsTelemetry(Outcome outcome, ProjectIndex.ProgramInfo info) {
		List<com.res.cobol.cics.CicsCommand> cmds = com.res.cobol.cics.CicsCommandRegistry.getCurrentProgramCommands();
		outcome.cicsCommands = new ArrayList<com.res.cobol.cics.CicsCommand>(cmds);
		boolean hasBatchIo = false;
		try {
			String text = new String(Files.readAllBytes(info.file), StandardCharsets.UTF_8).toUpperCase(Locale.ROOT);
			hasBatchIo = text.contains("FILE-CONTROL") || text.contains("SELECT ");
		} catch (IOException ignored) {
		}
		if (cmds.isEmpty()) {
			outcome.programType = "BATCH";
			outcome.capabilityCoverage = 1.0;
			outcome.generationStatus = "COMPLETE";
			outcome.readyToRunEligible = true;
			return;
		}
		outcome.programType = hasBatchIo ? "HYBRID" : "CICS_ONLINE";
		double score = 0.0;
		for (com.res.cobol.cics.CicsCommand cmd : cmds) {
			if (cmd.getSupportLevel() == com.res.cobol.cics.CicsCommand.SupportLevel.SUPPORTED) {
				score += 1.0;
			} else if (cmd.getSupportLevel() == com.res.cobol.cics.CicsCommand.SupportLevel.PARTIAL) {
				score += 0.5;
				outcome.partialOperations.add(cmd.getOperation().name() + "@L" + cmd.getSourceLine());
			} else {
				outcome.unsupportedOperations.add(cmd.getOperation().name() + "@L" + cmd.getSourceLine());
			}
		}
		outcome.capabilityCoverage = score / cmds.size();
		if (!outcome.unsupportedOperations.isEmpty() || !outcome.partialOperations.isEmpty()) {
			outcome.generationStatus = "PARTIAL";
		} else {
			outcome.generationStatus = "COMPLETE";
		}
		outcome.readyToRunEligible = outcome.unsupportedOperations.isEmpty();
	}

	private static String jsonList(List<String> items) {
		StringBuilder b = new StringBuilder("[");
		for (int i = 0; i < items.size(); i++) {
			if (i > 0) b.append(", ");
			b.append(json(items.get(i)));
		}
		return b.append("]").toString();
	}
}
