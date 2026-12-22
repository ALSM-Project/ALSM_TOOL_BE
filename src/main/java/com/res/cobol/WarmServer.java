package com.res.cobol;

import com.sun.net.httpserver.HttpExchange;
import com.sun.net.httpserver.HttpHandler;
import com.sun.net.httpserver.HttpServer;
import java.io.ByteArrayOutputStream;
import java.io.IOException;
import java.io.InputStream;
import java.io.OutputStream;
import java.io.PrintStream;
import java.net.InetSocketAddress;
import java.nio.charset.StandardCharsets;
import java.util.ArrayList;
import java.util.List;
import java.util.concurrent.Executors;
import java.util.regex.Matcher;
import java.util.regex.Pattern;

/**
 * Persistent Warm JVM HTTP server for {@link Main#run(String[])}.
 * Eliminates per-batch JVM cold-start overhead and preserves the in-memory
 * copybook cache in {@link Preprocessor} across batches.
 */
public class WarmServer {

	private static final Object RUN_LOCK = new Object();
	private static volatile boolean active = false;

	public static boolean isActive() {
		return active;
	}

	public static void main(String[] args) throws Exception {
		active = true;
		int port = 18080;
		for (int i = 0; i < args.length - 1; i++) {
			if ("--port".equals(args[i])) {
				port = Integer.parseInt(args[i + 1]);
			}
		}

		HttpServer server = HttpServer.create(new InetSocketAddress("127.0.0.1", port), 8);
		server.createContext("/health", new HttpHandler() {
			@Override
			public void handle(HttpExchange exchange) throws IOException {
				sendJson(exchange, 200, "{\"status\":\"ok\"}");
			}
		});

		server.createContext("/convert", new HttpHandler() {
			@Override
			public void handle(HttpExchange exchange) throws IOException {
				if (!"POST".equalsIgnoreCase(exchange.getRequestMethod())) {
					sendJson(exchange, 405, "{\"error\":\"Method not allowed\"}");
					return;
				}
				String body = readUtf8(exchange.getRequestBody());
				String projectDir = extractString(body, "projectDir");
				String outDir = extractString(body, "outDir");
				String basePackage = extractString(body, "basePackage");
				String encoding = extractString(body, "encoding");
				boolean verify = extractBoolean(body, "verify", false);
				List<String> only = extractStringArray(body, "only");

				if (projectDir == null || outDir == null || basePackage == null || only.isEmpty()) {
					sendJson(exchange, 400, "{\"error\":\"Missing required conversion parameters\"}");
					return;
				}

				List<String> cliArgs = new ArrayList<String>();
				cliArgs.add("-project");
				cliArgs.add(projectDir);
				cliArgs.add("-odir");
				cliArgs.add(outDir);
				cliArgs.add("-basePackage");
				cliArgs.add(basePackage);
				cliArgs.add("-only");
				cliArgs.add(joinComma(only));
				cliArgs.add(verify ? "-scaffold" : "-noverify");
				if (encoding != null && !encoding.isEmpty()) {
					cliArgs.add("-encoding");
					cliArgs.add(encoding);
				}

				int code;
				String stdoutText;
				String stderrText;
				synchronized (RUN_LOCK) {
					PrintStream origOut = System.out;
					PrintStream origErr = System.err;
					ByteArrayOutputStream outBuf = new ByteArrayOutputStream();
					ByteArrayOutputStream errBuf = new ByteArrayOutputStream();
					try {
						System.setOut(new PrintStream(outBuf, true, "UTF-8"));
						System.setErr(new PrintStream(errBuf, true, "UTF-8"));
						code = Main.run(cliArgs.toArray(new String[0]));
					} catch (Throwable t) {
						t.printStackTrace(System.err);
						code = 1;
					} finally {
						System.setOut(origOut);
						System.setErr(origErr);
					}
					stdoutText = new String(outBuf.toByteArray(), StandardCharsets.UTF_8);
					stderrText = new String(errBuf.toByteArray(), StandardCharsets.UTF_8);
				}

				String json = "{\"code\":" + code
						+ ",\"stdout\":" + quoteJson(stdoutText)
						+ ",\"stderr\":" + quoteJson(stderrText) + "}";
				sendJson(exchange, 200, json);
			}
		});

		server.setExecutor(Executors.newFixedThreadPool(2));
		server.start();
		System.out.println("ALSM_TOOL_BE WarmServer listening on 127.0.0.1:" + port);
	}

	private static String readUtf8(InputStream is) throws IOException {
		ByteArrayOutputStream buf = new ByteArrayOutputStream();
		byte[] tmp = new byte[4096];
		int n;
		while ((n = is.read(tmp)) != -1) {
			buf.write(tmp, 0, n);
		}
		return new String(buf.toByteArray(), StandardCharsets.UTF_8);
	}

	private static void sendJson(HttpExchange exchange, int status, String json) throws IOException {
		byte[] bytes = json.getBytes(StandardCharsets.UTF_8);
		exchange.getResponseHeaders().set("Content-Type", "application/json; charset=utf-8");
		exchange.sendResponseHeaders(status, bytes.length);
		OutputStream os = exchange.getResponseBody();
		try {
			os.write(bytes);
		} finally {
			os.close();
		}
	}

	private static String joinComma(List<String> items) {
		StringBuilder sb = new StringBuilder();
		for (int i = 0; i < items.size(); i++) {
			if (i > 0) sb.append(',');
			sb.append(items.get(i));
		}
		return sb.toString();
	}

	private static String extractString(String json, String key) {
		Pattern p = Pattern.compile("\"" + Pattern.quote(key) + "\"\\s*:\\s*\"((?:[^\"\\\\]|\\\\.)*)\"");
		Matcher m = p.matcher(json);
		return m.find() ? unescapeJson(m.group(1)) : null;
	}

	private static boolean extractBoolean(String json, String key, boolean fallback) {
		Pattern p = Pattern.compile("\"" + Pattern.quote(key) + "\"\\s*:\\s*(true|false)");
		Matcher m = p.matcher(json);
		return m.find() ? Boolean.parseBoolean(m.group(1)) : fallback;
	}

	private static List<String> extractStringArray(String json, String key) {
		List<String> items = new ArrayList<String>();
		Pattern arrPattern = Pattern.compile("\"" + Pattern.quote(key) + "\"\\s*:\\s*\\[(.*?)\\]", Pattern.DOTALL);
		Matcher arrMatcher = arrPattern.matcher(json);
		if (!arrMatcher.find()) return items;
		Pattern itemPattern = Pattern.compile("\"((?:[^\"\\\\]|\\\\.)*)\"");
		Matcher itemMatcher = itemPattern.matcher(arrMatcher.group(1));
		while (itemMatcher.find()) {
			items.add(unescapeJson(itemMatcher.group(1)));
		}
		return items;
	}

	private static String unescapeJson(String s) {
		StringBuilder out = new StringBuilder(s.length());
		for (int i = 0; i < s.length(); i++) {
			char c = s.charAt(i);
			if (c == '\\' && i + 1 < s.length()) {
				char next = s.charAt(++i);
				switch (next) {
					case '"': out.append('"'); break;
					case '\\': out.append('\\'); break;
					case '/': out.append('/'); break;
					case 'n': out.append('\n'); break;
					case 'r': out.append('\r'); break;
					case 't': out.append('\t'); break;
					default: out.append(next); break;
				}
			} else {
				out.append(c);
			}
		}
		return out.toString();
	}

	private static String quoteJson(String s) {
		if (s == null) return "null";
		StringBuilder sb = new StringBuilder(s.length() + 16);
		sb.append('"');
		for (int i = 0; i < s.length(); i++) {
			char c = s.charAt(i);
			switch (c) {
				case '"': sb.append("\\\""); break;
				case '\\': sb.append("\\\\"); break;
				case '\b': sb.append("\\b"); break;
				case '\f': sb.append("\\f"); break;
				case '\n': sb.append("\\n"); break;
				case '\r': sb.append("\\r"); break;
				case '\t': sb.append("\\t"); break;
				default:
					if (c < 0x20) {
						sb.append(String.format("\\u%04x", (int) c));
					} else {
						sb.append(c);
					}
			}
		}
		sb.append('"');
		return sb.toString();
	}
}
