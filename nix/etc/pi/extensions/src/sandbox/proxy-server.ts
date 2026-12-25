import { randomBytes } from "node:crypto";
import { readFile, writeFile } from "node:fs/promises";
import { homedir } from "node:os";
import { join } from "node:path";
import { MitmProxy, type MitmProxyRequest } from "./mitm-proxy.ts";
import { type CompiledProxyRule, proxyRuleMatches } from "./proxy-config.ts";

const PROXY_USERNAME = "pi-sandbox";
const PROXY_REALM = "pi-sandbox";
const SANDBOX_BUNDLE_PATH = "/.dropbear/proxy-ca-bundle.crt";
const SYSTEM_BUNDLE_PATH = join(homedir(), ".nix-profile/etc/ssl/certs/ca-bundle.crt");

export interface ProxyServerOptions {
	rules: CompiledProxyRule[];
	manuallyEnabled: ReadonlySet<string>;
	onStatsChanged: () => void;
	/** Test overrides; production uses the fixed Nix bundle and Node's default trust store. */
	systemBundlePath?: string;
	upstreamCaPath?: string;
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

	private constructor(
		private readonly proxy: MitmProxy,
		private readonly rules: CompiledProxyRule[],
		private readonly password: string,
		manuallyEnabled: ReadonlySet<string>,
		private readonly onStatsChanged: () => void,
	) {
		this.manualRuleNames = new Set(
			[...manuallyEnabled].filter((name) => rules.some((rule) => rule.name === name)),
		);
	}

	static async create(runtimeDir: string, options: ProxyServerOptions): Promise<SandboxProxyServer> {
		const password = randomBytes(24).toString("base64url");
		const upstreamCa = options.upstreamCaPath
			? await readFile(options.upstreamCaPath, "utf8")
			: undefined;
		let server: SandboxProxyServer;
		const proxy = await MitmProxy.create({
			username: PROXY_USERNAME,
			password,
			realm: PROXY_REALM,
			upstreamCa,
			shouldIntercept: (hostname) => server.shouldIntercept(hostname),
			onRequest: (request) => server.applyFirstMatchingRule(request),
		});
		server = new SandboxProxyServer(
			proxy,
			options.rules,
			password,
			options.manuallyEnabled,
			options.onStatsChanged,
		);
		try {
			const systemBundle = await readFile(options.systemBundlePath ?? SYSTEM_BUNDLE_PATH, "utf8");
			const bundle = `${systemBundle.trimEnd()}\n${proxy.caCertPem}`;
			await writeFile(join(runtimeDir, "proxy-ca-bundle.crt"), bundle, { mode: 0o644 });
			return server;
		} catch (error) {
			await proxy.close();
			throw error;
		}
	}

	get port(): number {
		return this.proxy.port;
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

	stop(): Promise<void> {
		return this.proxy.close();
	}

	private isEnabled(rule: CompiledProxyRule): boolean {
		return rule.defaultEnable || this.manualRuleNames.has(rule.name);
	}

	/** Only intercept TLS connections whose SNI matches at least one enabled rule's host. */
	private shouldIntercept(hostname: string): boolean {
		return this.rules.some(
			(rule) => this.isEnabled(rule) && rule.hostMatchers.some((matcher) => matcher.match(hostname)),
		);
	}

	private applyFirstMatchingRule({ method, url, headers }: MitmProxyRequest): void {
		try {
			const parts = { method, hostname: url.hostname, pathname: url.pathname };
			for (const rule of this.rules) {
				if (!this.isEnabled(rule) || !proxyRuleMatches(rule, parts)) continue;
				for (const [name, value] of Object.entries(rule.addHeaders)) {
					for (const existing of Object.keys(headers)) {
						if (existing.toLowerCase() === name.toLowerCase()) delete headers[existing];
					}
					headers[name] = value;
				}
				this.matchedRequests++;
				this.hitCounts.set(rule.name, (this.hitCounts.get(rule.name) ?? 0) + 1);
				this.onStatsChanged();
				break;
			}
		} catch {
			// Matching is deliberately fail-open: malformed input or a rule bug
			// must not turn this credential-injecting proxy into a network policy.
		}
	}
}
