import assert from "node:assert/strict";
import { execFile } from "node:child_process";
import { createServer as createHttpServer, request as httpRequest, type RequestListener, type Server } from "node:http";
import { createServer as createHttpsServer } from "node:https";
import { createConnection } from "node:net";
import { mkdtemp, readFile, rm } from "node:fs/promises";
import { join } from "node:path";
import { promisify } from "node:util";
import test from "node:test";
import { parseProxyConfig } from "../src/sandbox/proxy-config.ts";
import { SandboxProxyServer } from "../src/sandbox/proxy-server.ts";

const execFileAsync = promisify(execFile);
const certDir = process.env.PROXY_TEST_CERT_DIR;
assert.ok(certDir, "PROXY_TEST_CERT_DIR must point to the test certificate directory");

function listen(server: Server): Promise<number> {
	return new Promise((resolve, reject) => {
		server.once("error", reject);
		server.listen(0, "127.0.0.1", () => {
			const address = server.address();
			assert.ok(address && typeof address === "object");
			resolve(address.port);
		});
	});
}

function close(server: Server): Promise<void> {
	return new Promise((resolve) => server.close(() => resolve()));
}

async function curl(proxyUrl: string, url: string, bundle: string, ...extra: string[]) {
	const { stdout } = await execFileAsync("curl", [
		"--silent", "--show-error",
		"--proxy", proxyUrl,
		"--cacert", bundle,
		...extra,
		url,
	]);
	return JSON.parse(stdout) as {
		method: string;
		url: string;
		headers: Record<string, string>;
		body: string;
	};
}

test("authenticated HTTP/HTTPS proxy applies first matching enabled rule", async () => {
	const requests: Array<{ method: string; url: string }> = [];
	const handler: RequestListener = (request, response) => {
		const chunks: Buffer[] = [];
		request.on("data", (chunk: Buffer) => chunks.push(chunk));
		request.on("end", () => {
			requests.push({ method: request.method!, url: request.url! });
			response.writeHead(200, { "content-type": "application/json" });
			response.end(JSON.stringify({
				method: request.method,
				url: request.url,
				headers: request.headers,
				body: Buffer.concat(chunks).toString(),
			}));
		});
	};

	const httpTarget = createHttpServer(handler);
	const httpsTarget = createHttpsServer({
		key: await readFile(join(certDir!, "server.key"), "utf8"),
		cert: await readFile(join(certDir!, "server.crt"), "utf8"),
	}, handler);
	const httpPort = await listen(httpTarget);
	const httpsPort = await listen(httpsTarget);
	const runtimeDir = await mkdtemp(join(certDir!, "runtime-"));
	let proxy: SandboxProxyServer | undefined;

	try {
		const rules = parseProxyConfig(`
rules:
  - name: default-get
    default_enable: true
    host: 127.0.0.1
    method_path_regex: "GET /default"
    add_header:
      Authorization: Bearer default
  - name: manual-post
    host: 127.0.0.1
    method_path_regex: "POST /manual"
    add_header:
      Authorization: Bearer manual
      x-api-key: new-value
  - name: later-rule
    host: 127.0.0.1
    method_path_regex: ".* /manual"
    add_header:
      x-later: must-not-appear
`);
		const activeProxy = await SandboxProxyServer.create(runtimeDir, {
			rules,
			manuallyEnabled: new Set(),
			onStatsChanged: () => {},
			caParentDir: certDir,
			systemBundlePath: join(certDir!, "ca.crt"),
		});
		proxy = activeProxy;
		const proxyUrl = activeProxy.getEnvironment().HTTPS_PROXY;
		assert.match(proxyUrl, /^http:\/\/pi-sandbox:[A-Za-z0-9_-]{32}@127\.0\.0\.1:\d+$/);
		const bundle = join(runtimeDir, "proxy-ca-bundle.crt");

		const unauthenticatedStatus = await new Promise<number>((resolve, reject) => {
			const request = httpRequest({
				host: "127.0.0.1",
				port: activeProxy.port,
				path: `http://127.0.0.1:${httpPort}/default`,
				headers: { Host: `127.0.0.1:${httpPort}` },
				agent: false,
			}, (response) => {
				response.resume();
				response.on("end", () => resolve(response.statusCode!));
			});
			request.on("error", reject);
			request.end();
		});
		assert.equal(unauthenticatedStatus, 407);

		const connectResponse = await new Promise<string>((resolve, reject) => {
			const socket = createConnection(activeProxy.port, "127.0.0.1");
			let output = "";
			socket.on("connect", () => {
				socket.write(
					`CONNECT 127.0.0.1:${httpsPort} HTTP/1.1\r\n` +
					`Host: 127.0.0.1:${httpsPort}\r\n` +
					"Proxy-Authorization: Basic wrong\r\n\r\n",
				);
			});
			socket.on("data", (chunk) => { output += chunk.toString(); });
			socket.on("end", () => resolve(output));
			socket.on("error", reject);
		});
		assert.match(connectResponse, /407 Proxy Authentication Required/);

		const defaultResponse = await curl(proxyUrl, `http://127.0.0.1:${httpPort}/default?x=1`, bundle);
		assert.equal(defaultResponse.headers.authorization, "Bearer default");
		assert.equal(activeProxy.getStats().matchedRequests, 1);

		const unmatched = await curl(proxyUrl, `http://127.0.0.1:${httpPort}/plain`, bundle);
		assert.equal(unmatched.headers.authorization, undefined);
		assert.equal(activeProxy.getStats().matchedRequests, 1);

		assert.equal(activeProxy.enableRule("manual-post"), "enabled");
		assert.equal(activeProxy.getStats().enabledRules, 2);
		const httpsResponse = await curl(
			proxyUrl,
			`https://127.0.0.1:${httpsPort}/manual`,
			bundle,
			"--request", "POST",
			"--header", "authorization: old-value",
			"--header", "x-api-key: old-value",
			"--data", "request-body",
		);
		assert.equal(httpsResponse.headers.authorization, "Bearer manual");
		assert.equal(httpsResponse.headers["x-api-key"], "new-value");
		assert.equal(httpsResponse.headers["x-later"], undefined);
		assert.equal(httpsResponse.headers["proxy-authorization"], undefined);
		assert.equal(httpsResponse.body, "request-body");
		assert.equal(activeProxy.getStats().matchedRequests, 2);
		assert.equal(activeProxy.getRuleStatuses().find((rule) => rule.name === "manual-post")?.hits, 1);
		assert.equal(requests.length, 3);

		activeProxy.clearManualRules();
		assert.equal(activeProxy.getStats().enabledRules, 1);
		assert.equal(activeProxy.getStats().matchedRequests, 2);
		assert.equal(activeProxy.getRuleStatuses().find((rule) => rule.name === "manual-post")?.enabled, false);
		assert.equal(activeProxy.enableRule("manual-post"), "enabled");
	} finally {
		await proxy?.stop();
		await Promise.all([close(httpTarget), close(httpsTarget)]);
		await rm(runtimeDir, { recursive: true, force: true });
	}
});
