import { randomBytes, timingSafeEqual } from "node:crypto";
import { mkdtemp, readFile, rm, writeFile } from "node:fs/promises";
import { homedir } from "node:os";
import { join } from "node:path";
import { setTimeout as sleep } from "node:timers/promises";
import { Proxy, type IContext, type IWebSocketContext } from "http-mitm-proxy";
import { proxyRuleMatches, type CompiledProxyRule, type ProxyRequestParts } from "./proxy-config.ts";

const PROXY_USERNAME = "pi-sandbox";
const SANDBOX_BUNDLE_PATH = "/.dropbear/proxy-ca-bundle.crt";
const SYSTEM_BUNDLE_PATH = join(homedir(), ".nix-profile/etc/ssl/certs/ca-bundle.crt");
const AUTH_CHALLENGE = 'Basic realm="pi-sandbox"';

// http-mitm-proxy would print some debug log. suppress it globally.
console.debug = () => {};

export interface ProxyServerOptions {
	rules: CompiledProxyRule[];
	manuallyEnabled: ReadonlySet<string>;
	onStatsChanged: () => void;
	/** Test overrides; production uses pi's runtime dir and the fixed Nix bundle. */
	caParentDir?: string;
	systemBundlePath?: string;
}

export interface ProxyStats {
	enabledRules: number;
	matchedRequests: number;
}

export interface ProxyRuleStatus {
	name: string;
	hostPattern: string;
	methodPathPatterns?: readonly string[];
	enabled: boolean;
	enabledBy?: "default" | "manual";
	hits: number;
}

export type EnableRuleResult = "enabled" | "already-enabled" | "not-found";

/** A per-sandbox authenticated MITM proxy. Rule failures always fail open. */
export class SandboxProxyServer {
	private readonly manualRuleNames: Set<string>;
	private readonly hitCounts = new Map<string, number>();
	private matchedRequests = 0;
	private stopped = false;

	private constructor(
		private readonly proxy: Proxy,
		private readonly caDir: string,
		private readonly systemBundlePath: string,
		private readonly rules: CompiledProxyRule[],
		private readonly password: string,
		private readonly expectedCredentials: string,
		manuallyEnabled: ReadonlySet<string>,
		private readonly onStatsChanged: () => void,
	) {
		this.manualRuleNames = new Set(
			[...manuallyEnabled].filter((name) => rules.some((rule) => rule.name === name)),
		);
	}

	static async create(runtimeDir: string, options: ProxyServerOptions): Promise<SandboxProxyServer> {
		const caDir = await mkdtemp(join(options.caParentDir ?? "/pi-private", "sandbox-proxy-ca-"));
		const password = randomBytes(24).toString("base64url");
		const expectedCredentials = Buffer.from(`${PROXY_USERNAME}:${password}`).toString("base64");
		const proxy = new Proxy();
		const server = new SandboxProxyServer(
			proxy,
			caDir,
			options.systemBundlePath ?? SYSTEM_BUNDLE_PATH,
			options.rules,
			password,
			expectedCredentials,
			options.manuallyEnabled,
			options.onStatsChanged,
		);
		server.installHandlers();
		try {
			await server.listen();
			await server.writeCaBundle(runtimeDir);
			return server;
		} catch (error) {
			await server.stop();
			throw error;
		}
	}

	get port(): number {
		return this.proxy.httpPort;
	}

	getStats(): ProxyStats {
		return {
			enabledRules: this.rules.filter((rule) => this.isEnabled(rule)).length,
			matchedRequests: this.matchedRequests,
		};
	}

	getRuleStatuses(): ProxyRuleStatus[] {
		return this.rules.map((rule) => {
			const enabledBy = rule.defaultEnable ? "default" : this.manualRuleNames.has(rule.name) ? "manual" : undefined;
			return {
				name: rule.name,
				hostPattern: rule.hostPattern,
				methodPathPatterns: rule.methodPathRegexes?.map((regex) => regex.source),
				enabled: enabledBy !== undefined,
				enabledBy,
				hits: this.hitCounts.get(rule.name) ?? 0,
			};
		});
	}

	enableRule(name: string): EnableRuleResult {
		const rule = this.rules.find((candidate) => candidate.name === name);
		if (!rule) return "not-found";
		if (this.isEnabled(rule)) return "already-enabled";
		this.manualRuleNames.add(name);
		this.onStatsChanged();
		return "enabled";
	}

	clearManualRules(): void {
		this.manualRuleNames.clear();
		this.onStatsChanged();
	}

	/** Environment overrides for the remote shell. Credentials stay out of logs/UI. */
	getEnvironment(): Record<string, string> {
		const proxyUrl = `http://${PROXY_USERNAME}:${this.password}@127.0.0.1:${this.port}`;
		const noProxy = "localhost,127.0.0.1,::1";
		return {
			HTTP_PROXY: proxyUrl,
			http_proxy: proxyUrl,
			HTTPS_PROXY: proxyUrl,
			https_proxy: proxyUrl,
			NO_PROXY: noProxy,
			no_proxy: noProxy,
			NODE_USE_ENV_PROXY: "1",
			NODE_EXTRA_CA_CERTS: SANDBOX_BUNDLE_PATH,
			SSL_CERT_FILE: SANDBOX_BUNDLE_PATH,
			CURL_CA_BUNDLE: SANDBOX_BUNDLE_PATH,
			REQUESTS_CA_BUNDLE: SANDBOX_BUNDLE_PATH,
			GIT_SSL_CAINFO: SANDBOX_BUNDLE_PATH,
			GLAB_CA_CERT: SANDBOX_BUNDLE_PATH,
		};
	}

	async stop(): Promise<void> {
		if (this.stopped) return;
		this.stopped = true;

		const mainServer = this.proxy.httpServer;
		if (mainServer) {
			const tlsServers = new Set(
				Object.values(this.proxy.sslServers)
					.map((entry) => entry.server)
					.filter((server) => server !== undefined),
			);
			// forceSNI keeps the shared server separately from sslServers.
			if (this.proxy.httpsServer) tlsServers.add(this.proxy.httpsServer);
			const closed = new Promise<void>((resolve) => {
				mainServer.once("close", () => resolve());
			});
			this.proxy.close();
			mainServer.closeAllConnections();
			for (const server of tlsServers) server.closeAllConnections();
			// Upgraded sockets are not covered by closeAllConnections; never let them
			// prevent the sandbox lifecycle from completing.
			await Promise.race([closed, sleep(1000)]);
		}
		await rm(this.caDir, { recursive: true, force: true });
	}

	private async listen(): Promise<void> {
		await new Promise<void>((resolve, reject) => {
			this.proxy.listen({
				host: "127.0.0.1",
				port: 0,
				sslCaDir: this.caDir,
				keepAlive: true,
				forceSNI: true,
			}, (error) => {
				if (error) reject(error);
				else resolve();
			});
		});
	}

	private async writeCaBundle(runtimeDir: string): Promise<void> {
		const [systemBundle, generatedCa] = await Promise.all([
			readFile(this.systemBundlePath, "utf8"),
			readFile(join(this.caDir, "certs", "ca.pem"), "utf8"),
		]);
		const bundle = `${systemBundle.trimEnd()}\n${generatedCa.trimStart()}`;
		await writeFile(join(runtimeDir, "proxy-ca-bundle.crt"), bundle, { mode: 0o644 });
	}

	private installHandlers(): void {
		this.proxy.onConnect((request, socket, _head, callback) => {
			if (!this.isAuthorized(request.headers["proxy-authorization"])) {
				socket.end(
					"HTTP/1.1 407 Proxy Authentication Required\r\n" +
					`Proxy-Authenticate: ${AUTH_CHALLENGE}\r\n` +
					"Content-Length: 0\r\nConnection: close\r\n\r\n",
				);
				return;
			}
			callback();
		});

		this.proxy.onRequest((context, callback) => {
			if (!context.isSSL && !this.isAuthorized(context.clientToProxyRequest.headers["proxy-authorization"])) {
				context.proxyToClientResponse.writeHead(407, {
					"Proxy-Authenticate": AUTH_CHALLENGE,
					"Content-Length": "0",
					Connection: "close",
				});
				context.proxyToClientResponse.end();
				return;
			}
			try {
				this.applyFirstMatchingRule(context);
			} catch {
				// Matching is deliberately fail-open: malformed input or a rule bug
				// must not turn this credential-injecting proxy into a network policy.
			}
			callback();
		});

		this.proxy.onWebSocketConnection((context, callback) => {
			if (!context.isSSL && !this.isAuthorized(this.webSocketHeaders(context)["proxy-authorization"])) {
				context.clientToProxyWebSocket.close(1008, "Proxy authentication required");
				return;
			}
			callback();
		});
	}

	private isAuthorized(header: string | string[] | undefined): boolean {
		if (typeof header !== "string") return false;
		const match = /^Basic\s+(\S+)$/i.exec(header.trim());
		if (!match) return false;
		const supplied = Buffer.from(match[1]);
		const expected = Buffer.from(this.expectedCredentials);
		return supplied.length === expected.length && timingSafeEqual(supplied, expected);
	}

	private applyFirstMatchingRule(context: IContext): void {
		const options = context.proxyToServerRequestOptions;
		if (!options) return;
		const request = this.requestParts(context);
		for (const rule of this.rules) {
			if (!this.isEnabled(rule) || !proxyRuleMatches(rule, request)) continue;
			for (const [name, value] of Object.entries(rule.addHeaders)) {
				for (const existing of Object.keys(options.headers)) {
					if (existing.toLowerCase() === name.toLowerCase()) delete options.headers[existing];
				}
				options.headers[name] = value;
			}
			this.matchedRequests++;
			this.hitCounts.set(rule.name, (this.hitCounts.get(rule.name) ?? 0) + 1);
			this.onStatsChanged();
			break;
		}
	}

	private requestParts(context: IContext): ProxyRequestParts {
		const options = context.proxyToServerRequestOptions!;
		const requestTarget = options.path || context.clientToProxyRequest.url || "/";
		let url: URL;
		if (/^https?:\/\//i.test(requestTarget)) {
			url = new URL(requestTarget);
		} else {
			const host = options.host.includes(":") && !options.host.startsWith("[")
				? `[${options.host}]`
				: options.host;
			const port = options.port ? `:${options.port}` : "";
			const protocol = context.isSSL ? "https" : "http";
			url = new URL(requestTarget, `${protocol}://${host}${port}`);
		}
		return {
			method: options.method,
			hostname: url.hostname,
			pathname: url.pathname,
		};
	}

	private isEnabled(rule: CompiledProxyRule): boolean {
		return rule.defaultEnable || this.manualRuleNames.has(rule.name);
	}

	private webSocketHeaders(context: IWebSocketContext): Record<string, string | string[] | undefined> {
		return (context.clientToProxyWebSocket as unknown as {
			upgradeReq: { headers: Record<string, string | string[] | undefined> };
		}).upgradeReq.headers;
	}
}
