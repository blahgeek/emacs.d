import { timingSafeEqual } from "node:crypto";
import http from "node:http";
import https from "node:https";
import { type AddressInfo, connect as netConnect, isIP, type Socket } from "node:net";
import type { Duplex } from "node:stream";
import { TLSSocket } from "node:tls";
import { getExtensionData, readTlsClientHello } from "read-tls-client-hello";
import { MitmCa } from "./mitm-ca.ts";

const CLIENT_HELLO_TIMEOUT_MS = 10_000;
const SNI_HOSTNAME_RE = /^[a-z0-9.-]+$/i;

export interface MitmProxyRequest {
	method: string;
	url: URL;
	/** Headers forwarded upstream; handlers may mutate this object in place. */
	headers: http.IncomingHttpHeaders;
}

export interface MitmProxyOptions {
	username: string;
	password: string;
	realm?: string;
	/** Return true to TLS-intercept connections for this SNI hostname; false to tunnel raw TCP. */
	shouldIntercept: (hostname: string) => boolean;
	/** Called before forwarding each HTTP/HTTPS request. */
	onRequest?: (request: MitmProxyRequest) => void;
	/** CA bundle for verifying upstream HTTPS servers (defaults to Node's trust store). */
	upstreamCa?: string;
}

interface ConnectTarget {
	host: string;
	port: number;
}

function parseAuthority(authority: string): ConnectTarget | undefined {
	const match = /^(?:\[([^\]]+)\]|([^:]+)):(\d+)$/.exec(authority);
	if (!match) return undefined;
	const port = Number(match[3]);
	if (!Number.isInteger(port) || port <= 0 || port > 65535) return undefined;
	return { host: match[1] ?? match[2], port };
}

function stripBrackets(hostname: string): string {
	return hostname.startsWith("[") && hostname.endsWith("]") ? hostname.slice(1, -1) : hostname;
}

function stripProxyHeaders(headers: http.IncomingHttpHeaders): http.IncomingHttpHeaders {
	const result: http.IncomingHttpHeaders = {};
	for (const [name, value] of Object.entries(headers)) {
		if (!/^proxy-/i.test(name)) result[name] = value;
	}
	return result;
}

function parseRequestUrl(
	req: http.IncomingMessage,
	protocol: "http:" | "https:",
	fallbackHost?: string,
): URL | undefined {
	try {
		const target = req.url || "/";
		if (/^https?:\/\//i.test(target)) return new URL(target);
		const host = req.headers.host ?? (fallbackHost?.includes(":") ? `[${fallbackHost}]` : fallbackHost);
		return host ? new URL(target, `${protocol}//${host}`) : undefined;
	} catch {
		return undefined;
	}
}

function writeRawResponse(socket: Duplex, response: http.IncomingMessage): void {
	const lines = [`HTTP/1.1 ${response.statusCode} ${response.statusMessage ?? ""}`];
	for (let i = 0; i < response.rawHeaders.length; i += 2) {
		lines.push(`${response.rawHeaders[i]}: ${response.rawHeaders[i + 1]}`);
	}
	socket.write(`${lines.join("\r\n")}\r\n\r\n`);
}

async function readSniHostname(socket: Socket): Promise<string | undefined> {
	try {
		const hello = await readTlsClientHello(socket);
		const serverName = getExtensionData(hello, 0x0000)?.serverName;
		if (typeof serverName !== "string" || serverName.length === 0 || serverName.length > 253) return undefined;
		if (!SNI_HOSTNAME_RE.test(serverName)) return undefined;
		return serverName.toLowerCase();
	} catch {
		return undefined;
	}
}

/**
 * Minimal single-port authenticated HTTP(S) MITM proxy.
 *
 * Only one TCP port is opened (plain HTTP proxy). For CONNECT tunnels, the TLS
 * ClientHello SNI is inspected first: hostnames accepted by `shouldIntercept`
 * are terminated in-memory with a per-host leaf certificate and fed into an
 * un-listening `http.Server`; everything else (including missing/invalid SNI)
 * is tunneled as raw TCP without interception.
 */
export class MitmProxy {
	private readonly server: http.Server;
	private readonly mitmServer: http.Server;
	private readonly httpAgent = new http.Agent({ keepAlive: true });
	private readonly httpsAgent: https.Agent;
	private readonly sockets = new Set<Duplex>();
	private readonly tunnelTargets = new WeakMap<Socket, ConnectTarget>();
	private readonly expectedCredentials: Buffer;
	private readonly authChallenge: string;
	private closed = false;

	private constructor(
		private readonly ca: MitmCa,
		private readonly options: MitmProxyOptions,
	) {
		this.expectedCredentials = Buffer.from(
			Buffer.from(`${options.username}:${options.password}`).toString("base64"),
		);
		this.authChallenge = `Basic realm="${options.realm ?? "mitm-proxy"}"`;
		this.httpsAgent = new https.Agent({
			keepAlive: true,
			...(options.upstreamCa ? { ca: options.upstreamCa } : {}),
		});

		this.server = http.createServer((req, res) => this.handleRequest(req, res, false));
		this.mitmServer = http.createServer((req, res) => this.handleRequest(req, res, true));
		this.server.on("connect", (req, socket, head) => {
			void this.handleConnect(req, socket as Socket, head);
		});
		this.server.on("upgrade", (req, socket, head) => this.handleUpgrade(req, socket, head, false));
		this.mitmServer.on("upgrade", (req, socket, head) => this.handleUpgrade(req, socket, head, true));
		this.server.on("clientError", (_err, socket) => socket.destroy());
		this.mitmServer.on("clientError", (_err, socket) => socket.destroy());
		this.server.on("error", () => {});
	}

	static async create(options: MitmProxyOptions): Promise<MitmProxy> {
		const ca = await MitmCa.create();
		const proxy = new MitmProxy(ca, options);
		try {
			await new Promise<void>((resolve, reject) => {
				proxy.server.once("error", reject);
				proxy.server.listen(0, "127.0.0.1", () => {
					proxy.server.removeListener("error", reject);
					resolve();
				});
			});
			return proxy;
		} catch (error) {
			await proxy.close();
			throw error;
		}
	}

	get port(): number {
		return (this.server.address() as AddressInfo).port;
	}

	get caCertPem(): string {
		return this.ca.caCertPem;
	}

	async close(): Promise<void> {
		if (this.closed) return;
		this.closed = true;
		const closed = new Promise<void>((resolve) => {
			if (!this.server.listening) resolve();
			else this.server.close(() => resolve());
		});
		this.server.closeAllConnections();
		this.mitmServer.closeAllConnections();
		for (const socket of this.sockets) socket.destroy();
		this.sockets.clear();
		this.httpAgent.destroy();
		this.httpsAgent.destroy();
		await closed;
	}

	private trackSocket(socket: Duplex): void {
		this.sockets.add(socket);
		socket.once("close", () => this.sockets.delete(socket));
	}

	private isAuthorized(header: string | string[] | undefined): boolean {
		if (typeof header !== "string") return false;
		const match = /^Basic\s+(\S+)$/i.exec(header.trim());
		if (!match) return false;
		const supplied = Buffer.from(match[1]);
		return supplied.length === this.expectedCredentials.length && timingSafeEqual(supplied, this.expectedCredentials);
	}

	private handleRequest(req: http.IncomingMessage, res: http.ServerResponse, isTls: boolean): void {
		if (!isTls && !this.isAuthorized(req.headers["proxy-authorization"])) {
			res.writeHead(407, {
				"Proxy-Authenticate": this.authChallenge,
				"Content-Length": "0",
				Connection: "close",
			});
			res.end();
			return;
		}

		const target = isTls ? this.tunnelTargets.get(req.socket) : undefined;
		const url = parseRequestUrl(req, isTls ? "https:" : "http:", target?.host);
		if (!url) {
			res.writeHead(400, { "Content-Length": "0", Connection: "close" });
			res.end();
			return;
		}

		const headers = stripProxyHeaders(req.headers);
		this.options.onRequest?.({ method: req.method ?? "GET", url, headers });

		const upstream = (isTls ? https : http).request(
			this.upstreamOptions(req.method ?? "GET", url, headers, isTls, target),
			(upstreamRes) => {
				res.writeHead(upstreamRes.statusCode ?? 502, upstreamRes.statusMessage, upstreamRes.headers);
				upstreamRes.pipe(res);
				upstreamRes.on("error", () => res.destroy());
			},
		);
		upstream.on("error", () => {
			if (!res.headersSent) res.writeHead(502, { "Content-Length": "0", Connection: "close" });
			res.end();
		});
		req.on("error", () => upstream.destroy());
		res.on("close", () => {
			if (!res.writableFinished) upstream.destroy();
		});
		req.pipe(upstream);
	}

	private handleUpgrade(req: http.IncomingMessage, socket: Duplex, head: Buffer, isTls: boolean): void {
		if (!isTls && !this.isAuthorized(req.headers["proxy-authorization"])) {
			socket.end(
				"HTTP/1.1 407 Proxy Authentication Required\r\n" +
				`Proxy-Authenticate: ${this.authChallenge}\r\n` +
				"Content-Length: 0\r\nConnection: close\r\n\r\n",
			);
			return;
		}

		const target = isTls ? this.tunnelTargets.get(req.socket) : undefined;
		const url = parseRequestUrl(req, isTls ? "https:" : "http:", target?.host);
		if (!url) {
			socket.end("HTTP/1.1 400 Bad Request\r\nContent-Length: 0\r\nConnection: close\r\n\r\n");
			return;
		}

		const headers = stripProxyHeaders(req.headers);
		headers.connection = "Upgrade";
		headers.upgrade = req.headers.upgrade ?? "websocket";

		const upstream = (isTls ? https : http).request(
			this.upstreamOptions(req.method ?? "GET", url, headers, isTls, target),
		);
		upstream.on("upgrade", (upstreamRes, upstreamSocket, upstreamHead) => {
			this.trackSocket(socket);
			this.trackSocket(upstreamSocket);
			writeRawResponse(socket, upstreamRes);
			if (upstreamHead.length > 0) socket.write(upstreamHead);
			if (head.length > 0) upstreamSocket.write(head);
			socket.pipe(upstreamSocket);
			upstreamSocket.pipe(socket);
			socket.resume();
			socket.on("error", () => upstreamSocket.destroy());
			upstreamSocket.on("error", () => socket.destroy());
			socket.on("close", () => upstreamSocket.destroy());
			upstreamSocket.on("close", () => socket.destroy());
		});
		upstream.on("response", (upstreamRes) => {
			writeRawResponse(socket, upstreamRes);
			upstreamRes.pipe(socket);
		});
		upstream.on("error", () => socket.destroy());
		socket.on("error", () => upstream.destroy());
		socket.on("close", () => upstream.destroy());
		upstream.end();
	}

	private upstreamOptions(
		method: string,
		url: URL,
		headers: http.IncomingHttpHeaders,
		isTls: boolean,
		target?: ConnectTarget,
	): https.RequestOptions {
		const urlHost = stripBrackets(url.hostname);
		const options: https.RequestOptions = {
			hostname: target?.host ?? urlHost,
			port: target?.port ?? (url.port ? Number(url.port) : isTls ? 443 : 80),
			method,
			path: `${url.pathname}${url.search}`,
			headers,
			agent: isTls ? this.httpsAgent : this.httpAgent,
		};
		if (isTls && !isIP(urlHost)) options.servername = urlHost;
		return options;
	}

	private async handleConnect(req: http.IncomingMessage, socket: Socket, head: Buffer): Promise<void> {
		if (!this.isAuthorized(req.headers["proxy-authorization"])) {
			socket.end(
				"HTTP/1.1 407 Proxy Authentication Required\r\n" +
				`Proxy-Authenticate: ${this.authChallenge}\r\n` +
				"Content-Length: 0\r\nConnection: close\r\n\r\n",
			);
			return;
		}

		const target = parseAuthority(req.url ?? "");
		if (!target) {
			socket.end("HTTP/1.1 400 Bad Request\r\nContent-Length: 0\r\nConnection: close\r\n\r\n");
			return;
		}

		this.trackSocket(socket);
		socket.on("error", () => socket.destroy());
		if (head.length > 0) {
			socket.pause();
			socket.unshift(head);
		}
		socket.write("HTTP/1.1 200 Connection Established\r\n\r\n");

		socket.setTimeout(CLIENT_HELLO_TIMEOUT_MS, () => socket.destroy());
		const sni = await readSniHostname(socket);
		socket.setTimeout(0);
		if (socket.destroyed || this.closed) return;

		if (!sni || !this.shouldIntercept(sni)) {
			this.passthrough(socket, target);
			return;
		}

		try {
			const secureContext = await this.ca.getSecureContext(sni);
			if (socket.destroyed || this.closed) return;
			socket.pause();
			const tlsSocket = new TLSSocket(socket, {
				isServer: true,
				secureContext,
				ALPNProtocols: ["http/1.1"],
			});
			this.tunnelTargets.set(tlsSocket, target);
			tlsSocket.on("error", () => tlsSocket.destroy());
			tlsSocket.once("secure", () => {
				if (this.closed) tlsSocket.destroy();
				else this.mitmServer.emit("connection", tlsSocket);
			});
		} catch {
			socket.destroy();
		}
	}

	private shouldIntercept(hostname: string): boolean {
		try {
			return this.options.shouldIntercept(hostname);
		} catch {
			return false;
		}
	}

	private passthrough(client: Socket, target: ConnectTarget): void {
		const upstream = netConnect({ host: target.host, port: target.port });
		this.trackSocket(upstream);
		upstream.once("connect", () => {
			client.pipe(upstream);
			upstream.pipe(client);
			client.resume();
		});
		upstream.on("error", () => client.destroy());
		client.on("error", () => upstream.destroy());
		upstream.on("close", () => client.destroy());
		client.on("close", () => upstream.destroy());
	}
}
