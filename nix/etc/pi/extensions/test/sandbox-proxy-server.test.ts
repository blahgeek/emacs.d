import "reflect-metadata";
import assert from "node:assert/strict";
import { execFile } from "node:child_process";
import { createPrivateKey, webcrypto, X509Certificate } from "node:crypto";
import { once } from "node:events";
import { mkdtemp, readdir, readFile, readlink, rm, writeFile } from "node:fs/promises";
import { createServer as createHttpServer, request as httpRequest, type RequestListener, type Server } from "node:http";
import { createServer as createHttpsServer } from "node:https";
import { createConnection, type Socket } from "node:net";
import { tmpdir } from "node:os";
import { join } from "node:path";
import { connect as tlsConnect } from "node:tls";
import test from "node:test";
import { promisify } from "node:util";
import * as x509 from "@peculiar/x509";
import { MitmCa, randomSerialNumber } from "../src/sandbox/mitm-ca.ts";
import { parseProxyConfig } from "../src/sandbox/proxy-config.ts";
import { SandboxProxyServer } from "../src/sandbox/proxy-server.ts";

const execFileAsync = promisify(execFile);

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
	server.closeAllConnections();
	return new Promise((resolve) => server.close(() => resolve()));
}

/** Listening TCP ports owned by this process (Linux /proc). */
async function listeningPorts(): Promise<Set<number>> {
	const socketInodes = new Set<string>();
	for (const fd of await readdir("/proc/self/fd")) {
		try {
			const match = /^socket:\[(\d+)\]$/.exec(await readlink(`/proc/self/fd/${fd}`));
			if (match) socketInodes.add(match[1]);
		} catch {}
	}
	const ports = new Set<number>();
	for (const path of ["/proc/self/net/tcp", "/proc/self/net/tcp6"]) {
		const content = await readFile(path, "utf8").catch(() => "");
		for (const line of content.split("\n").slice(1)) {
			const cols = line.trim().split(/\s+/);
			if (cols.length >= 10 && cols[3] === "0A" && socketInodes.has(cols[9])) {
				ports.add(Number.parseInt(cols[1].split(":")[1], 16));
			}
		}
	}
	return ports;
}

async function generateUpstreamCert(dir: string) {
	const alg = { name: "ECDSA", namedCurve: "P-256", hash: "SHA-256" };
	const notBefore = new Date(Date.now() - 3600_000);
	const notAfter = new Date(Date.now() + 24 * 3600_000);
	const caKeys = await webcrypto.subtle.generateKey(alg, true, ["sign", "verify"]);
	const caCert = await x509.X509CertificateGenerator.createSelfSigned({
		serialNumber: "01",
		name: "CN=Test Upstream CA",
		notBefore,
		notAfter,
		keys: caKeys,
		signingAlgorithm: alg,
		extensions: [
			new x509.BasicConstraintsExtension(true, undefined, true),
			new x509.KeyUsagesExtension(x509.KeyUsageFlags.keyCertSign | x509.KeyUsageFlags.digitalSignature, true),
		],
	});
	const serverKeys = await webcrypto.subtle.generateKey(alg, true, ["sign", "verify"]);
	const serverCert = await x509.X509CertificateGenerator.create({
		serialNumber: "02",
		subject: "CN=proxy.test",
		issuer: caCert.subject,
		notBefore,
		notAfter,
		publicKey: serverKeys.publicKey,
		signingKey: caKeys.privateKey,
		signingAlgorithm: alg,
		extensions: [
			new x509.BasicConstraintsExtension(false, undefined, true),
			new x509.KeyUsagesExtension(x509.KeyUsageFlags.digitalSignature, true),
			new x509.ExtendedKeyUsageExtension(["1.3.6.1.5.5.7.3.1"]),
			new x509.SubjectAlternativeNameExtension([
				{ type: "dns", value: "localhost" },
				{ type: "dns", value: "passthrough.test" },
				{ type: "ip", value: "127.0.0.1" },
			]),
		],
	});
	const pkcs8 = await webcrypto.subtle.exportKey("pkcs8", serverKeys.privateKey);
	const serverKeyPem = createPrivateKey({ key: Buffer.from(pkcs8), format: "der", type: "pkcs8" })
		.export({ type: "pkcs8", format: "pem" });
	const caPath = join(dir, "upstream-ca.crt");
	await writeFile(caPath, caCert.toString("pem"));
	return { caPath, key: serverKeyPem, cert: serverCert.toString("pem") };
}

function cleanEnv(): NodeJS.ProcessEnv {
	const env = { ...process.env };
	for (const key of ["HTTP_PROXY", "http_proxy", "HTTPS_PROXY", "https_proxy", "NO_PROXY", "no_proxy"]) {
		delete env[key];
	}
	return env;
}

async function curl(proxyUrl: string, url: string, bundle: string, ...extra: string[]) {
	const { stdout } = await execFileAsync(
		"curl",
		["--silent", "--show-error", "--proxy", proxyUrl, "--cacert", bundle, ...extra, url],
		{ env: cleanEnv() },
	);
	return JSON.parse(stdout) as {
		method: string;
		url: string;
		headers: Record<string, string>;
		body: string;
	};
}

/** Open an authenticated CONNECT tunnel and return the raw socket. */
async function openConnectTunnel(proxyPort: number, proxyUrl: string, target: string): Promise<Socket> {
	const auth = new URL(proxyUrl);
	const credentials = Buffer.from(`${auth.username}:${auth.password}`).toString("base64");
	const socket = createConnection(proxyPort, "127.0.0.1");
	await once(socket, "connect");
	socket.write(
		`CONNECT ${target} HTTP/1.1\r\n` +
		`Host: ${target}\r\n` +
		`Proxy-Authorization: Basic ${credentials}\r\n\r\n`,
	);
	let response = "";
	while (!response.includes("\r\n\r\n")) {
		const [chunk] = (await once(socket, "data")) as [Buffer];
		response += chunk.toString("latin1");
	}
	assert.match(response, /^HTTP\/1\.1 200 /);
	return socket;
}

/** Perform a minimal WebSocket-style Upgrade handshake and verify bidirectional echo. */
async function testUpgradeEcho(socket: Socket, hostHeader: string, path: string, extraHeaders = ""): Promise<string> {
	socket.write(
		`GET ${path} HTTP/1.1\r\n` +
		`Host: ${hostHeader}\r\n` +
		"Connection: Upgrade\r\n" +
		"Upgrade: websocket\r\n" +
		extraHeaders +
		"\r\n",
	);
	let buffer = "";
	while (!buffer.includes("\r\n\r\n")) {
		const [chunk] = (await once(socket, "data")) as [Buffer];
		buffer += chunk.toString("latin1");
	}
	const [headerPart, ...rest] = buffer.split("\r\n\r\n");
	assert.match(headerPart, /^HTTP\/1\.1 101 /);
	let echoed = rest.join("\r\n\r\n");
	if (!echoed) {
		socket.write("ping-frame");
		const [chunk] = (await once(socket, "data")) as [Buffer];
		echoed = chunk.toString();
	}
	socket.destroy();
	return echoed;
}

test("MitmCa issues valid certificates with positive DER serial numbers", async () => {
	for (let i = 0; i < 64; i++) {
		assert.match(randomSerialNumber(), /^[0-7][0-9a-f]{31}$/);
	}
	const ca = await MitmCa.create();
	const caCert = new X509Certificate(ca.caCertPem);
	assert.equal(caCert.ca, true);
	assert.match(caCert.serialNumber, /^[0-7][0-9A-F]{31}$/);
	const ctx1 = await ca.getSecureContext("localhost");
	const ctx2 = await ca.getSecureContext("localhost");
	assert.equal(ctx1, ctx2);
});

test("authenticated HTTP/HTTPS proxy intercepts matching SNI and passes through others", async () => {
	const certDir = await mkdtemp(join(tmpdir(), "sandbox-proxy-test-"));
	const runtimeDir = await mkdtemp(join(certDir, "runtime-"));
	const upstream = await generateUpstreamCert(certDir);

	const handler: RequestListener = (request, response) => {
		const chunks: Buffer[] = [];
		request.on("data", (chunk: Buffer) => chunks.push(chunk));
		request.on("end", () => {
			response.writeHead(200, { "content-type": "application/json" });
			response.end(JSON.stringify({
				method: request.method,
				url: request.url,
				headers: request.headers,
				body: Buffer.concat(chunks).toString(),
			}));
		});
	};
	const upgradeHandler = (request: unknown, socket: Socket) => {
		void request;
		socket.write(
			"HTTP/1.1 101 Switching Protocols\r\n" +
			"Connection: Upgrade\r\n" +
			"Upgrade: websocket\r\n\r\n",
		);
		socket.pipe(socket);
	};

	const httpTarget = createHttpServer(handler);
	httpTarget.on("upgrade", upgradeHandler);
	const httpsTarget = createHttpsServer({ key: upstream.key, cert: upstream.cert }, handler);
	httpsTarget.on("upgrade", upgradeHandler);
	const httpPort = await listen(httpTarget);
	const httpsPort = await listen(httpsTarget);
	const portsBeforeProxy = await listeningPorts();
	let proxy: SandboxProxyServer | undefined;

	try {
		const rules = parseProxyConfig(`
rules:
  - name: default-get
    default_enable: true
    host: [127.0.0.1, localhost]
    method_path_regex: "GET /default"
    add_header:
      Authorization: Bearer default
  - name: manual-post
    host: localhost
    method_path_regex: "POST /manual"
    add_header:
      Authorization: Bearer manual
      x-api-key: new-value
  - name: later-rule
    host: localhost
    method_path_regex: ".* /manual"
    add_header:
      x-later: must-not-appear
`);
		const activeProxy = await SandboxProxyServer.create(runtimeDir, {
			rules,
			manuallyEnabled: new Set(),
			onStatsChanged: () => {},
			systemBundlePath: upstream.caPath,
			upstreamCaPath: upstream.caPath,
		});
		proxy = activeProxy;

		// Only one new listening TCP port may be opened by the proxy.
		const addedPorts = [...(await listeningPorts())].filter((port) => !portsBeforeProxy.has(port));
		assert.deepEqual(addedPorts, [activeProxy.port]);

		const proxyUrl = activeProxy.getEnvironment().HTTPS_PROXY;
		assert.match(proxyUrl, /^http:\/\/pi-sandbox:[A-Za-z0-9_-]{32}@127\.0\.0\.1:\d+$/);
		const bundle = join(runtimeDir, "proxy-ca-bundle.crt");
		assert.ok((await readFile(bundle, "utf8")).includes("BEGIN CERTIFICATE"));

		// Unauthenticated plain HTTP -> 407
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

		// Unauthenticated CONNECT -> 407
		const connectResponse = await new Promise<string>((resolve, reject) => {
			const socket = createConnection(activeProxy.port, "127.0.0.1");
			let output = "";
			socket.on("connect", () => {
				socket.write(
					`CONNECT localhost:${httpsPort} HTTP/1.1\r\n` +
					`Host: localhost:${httpsPort}\r\n` +
					"Proxy-Authorization: Basic wrong\r\n\r\n",
				);
			});
			socket.on("data", (chunk) => { output += chunk.toString(); });
			socket.on("end", () => resolve(output));
			socket.on("error", reject);
		});
		assert.match(connectResponse, /407 Proxy Authentication Required/);

		// Unauthenticated plain WS upgrade -> 407
		const unauthWs = createConnection(activeProxy.port, "127.0.0.1");
		await once(unauthWs, "connect");
		let ws407 = "";
		unauthWs.on("data", (chunk) => { ws407 += chunk.toString(); });
		unauthWs.write(
			`GET http://127.0.0.1:${httpPort}/ws HTTP/1.1\r\n` +
			`Host: 127.0.0.1:${httpPort}\r\nConnection: Upgrade\r\nUpgrade: websocket\r\n\r\n`,
		);
		await once(unauthWs, "end");
		assert.match(ws407, /407 Proxy Authentication Required/);

		// Authenticated HTTP rule matching
		const defaultResponse = await curl(proxyUrl, `http://127.0.0.1:${httpPort}/default?x=1`, bundle);
		assert.equal(defaultResponse.headers.authorization, "Bearer default");
		assert.equal(defaultResponse.headers["proxy-authorization"], undefined);
		assert.equal(activeProxy.getStats().matchedRequests, 1);

		const unmatched = await curl(proxyUrl, `http://127.0.0.1:${httpPort}/plain`, bundle);
		assert.equal(unmatched.headers.authorization, undefined);
		assert.equal(activeProxy.getStats().matchedRequests, 1);

		// Authenticated plain WS upgrade echo
		const wsAuth = Buffer.from(`${new URL(proxyUrl).username}:${new URL(proxyUrl).password}`).toString("base64");
		const wsSocket = createConnection(activeProxy.port, "127.0.0.1");
		await once(wsSocket, "connect");
		assert.equal(
			await testUpgradeEcho(
				wsSocket,
				`127.0.0.1:${httpPort}`,
				`http://127.0.0.1:${httpPort}/ws`,
				`Proxy-Authorization: Basic ${wsAuth}\r\n`,
			),
			"ping-frame",
		);

		// Enable manual rule and verify HTTPS MITM with SNI
		assert.equal(activeProxy.enableRule("manual-post"), "enabled");
		assert.equal(activeProxy.getStats().enabledRules, 2);
		const httpsResponse = await curl(
			proxyUrl,
			`https://localhost:${httpsPort}/manual`,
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

		// Authenticated WSS upgrade echo through MITM tunnel
		const wssRaw = await openConnectTunnel(activeProxy.port, proxyUrl, `localhost:${httpsPort}`);
		const wssTls = tlsConnect({
			socket: wssRaw,
			servername: "localhost",
			ca: await readFile(bundle, "utf8"),
			ALPNProtocols: ["http/1.1"],
		});
		await once(wssTls, "secureConnect");
		assert.equal(await testUpgradeEcho(wssTls, `localhost:${httpsPort}`, "/ws"), "ping-frame");

		// Unmatched SNI passes through end-to-end (verified using ONLY upstream CA, not proxy bundle).
		// --connect-to makes curl send CONNECT 127.0.0.1:<port> while keeping TLS SNI "passthrough.test".
		const passthroughSni = await curl(
			proxyUrl,
			`https://passthrough.test:${httpsPort}/default`,
			upstream.caPath,
			"--connect-to", `passthrough.test:${httpsPort}:127.0.0.1:${httpsPort}`,
		);
		assert.equal(passthroughSni.headers.authorization, undefined);
		assert.equal(activeProxy.getStats().matchedRequests, 2);

		// No SNI (IP literal) also passes through without MITM, even though a rule matches 127.0.0.1
		const passthroughNoSni = await curl(
			proxyUrl,
			`https://127.0.0.1:${httpsPort}/default`,
			upstream.caPath,
		);
		assert.equal(passthroughNoSni.headers.authorization, undefined);
		assert.equal(activeProxy.getStats().matchedRequests, 2);

		activeProxy.clearManualRules();
		assert.equal(activeProxy.getStats().enabledRules, 1);
		assert.equal(activeProxy.getStats().matchedRequests, 2);
		assert.equal(activeProxy.getRuleStatuses().find((rule) => rule.name === "manual-post")?.enabled, false);
		assert.equal(activeProxy.enableRule("manual-post"), "enabled");
	} finally {
		await proxy?.stop();
		await Promise.all([close(httpTarget), close(httpsTarget)]);
		await rm(certDir, { recursive: true, force: true });
	}
});
