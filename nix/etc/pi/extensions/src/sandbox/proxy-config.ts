/**
 * HTTP proxy rule configuration:
 *   <agent-dir>/sandbox-http-proxy.yaml
 *   <agent-dir>/sandbox-http-proxy.local.yaml
 *
 * The local file is optional and has higher priority. Its rules simply come
 * first, without overriding or deduplicating same-named rules. Enabling a name
 * enables all rules with that name. Either file may be used alone.
 *
 * rules:
 *   - name: github-readonly       # no whitespace; duplicates are allowed
 *     default_enable: true        # optional, defaults to false
 *     host: api.github.com        # required hostname glob, e.g. *.github.com
 *     method: [GET, HEAD]         # optional string or string array
 *     path_regex:                 # optional string or string array; full path match
 *       - /repos/xxx/yyy          # query strings are not part of the match
 *     add_header:                 # headers to add or replace case-insensitively
 *       Authorization: "Bearer ${XXX_TOKEN}"
 *
 * Enabled rules are evaluated in configuration order and the first match wins.
 * Unmatched requests pass through unchanged. ${VAR_NAME} in header values is
 * expanded once while loading the file; missing variables become empty strings
 * and expansion is not recursive. Values containing $(...) are then evaluated
 * by bash. Command execution is synchronous and YAML files are fully trusted.
 */

import { execFileSync } from "node:child_process";
import { readFile } from "node:fs/promises";
import { Minimatch } from "minimatch";
import { parse as parseYaml } from "yaml";

export interface CompiledProxyRule {
	name: string;
	defaultEnable: boolean;
	hostPattern: string;
	hostMatcher: Minimatch;
	methods?: ReadonlySet<string>;
	pathRegexes?: readonly RegExp[];
	addHeaders: Readonly<Record<string, string>>;
}

export interface ProxyConfigLoadResult {
	rules: CompiledProxyRule[];
	warning?: string;
}

function isRecord(value: unknown): value is Record<string, unknown> {
	return typeof value === "object" && value !== null && !Array.isArray(value);
}

function optionalStringArray(value: unknown, field: string): string[] | undefined {
	if (value === undefined) return undefined;
	const result = typeof value === "string" ? [value] : value;
	if (!Array.isArray(result) || result.length === 0 || result.some((item) => typeof item !== "string" || item.length === 0)) {
		throw new Error(`${field} must be a string or a non-empty string array`);
	}
	return result as string[];
}

function substituteEnvironment(value: string, env: NodeJS.ProcessEnv): string {
	const expanded = value.replace(/\$\{([A-Za-z_][A-Za-z0-9_]*)\}/g, (_match, name: string) => env[name] ?? "");
	if (!expanded.includes("$(")) return expanded;
	return execFileSync("bash", ["-c", `printf '%s' "${expanded}"`], {
		env,
		encoding: "utf8",
		timeout: 5000,
		maxBuffer: 1024 * 1024,
	});
}

function parseRule(value: unknown, index: number, env: NodeJS.ProcessEnv): CompiledProxyRule {
	if (!isRecord(value)) throw new Error(`rules[${index}] must be an object`);
	const name = value.name;
	const hostPattern = value.host;
	if (typeof name !== "string" || !/^\S+$/.test(name)) {
		throw new Error(`rules[${index}].name must be a non-empty string without whitespace`);
	}
	if (typeof hostPattern !== "string" || hostPattern.length === 0 || /[/?#]/.test(hostPattern)) {
		throw new Error(`${name}: host must be a hostname glob`);
	}
	if (value.default_enable !== undefined && typeof value.default_enable !== "boolean") {
		throw new Error(`${name}: default_enable must be a boolean`);
	}
	if (!isRecord(value.add_header) || Object.values(value.add_header).some((header) => typeof header !== "string")) {
		throw new Error(`${name}: add_header must contain string values`);
	}

	const methods = optionalStringArray(value.method, "method")?.map((method) => method.toUpperCase());
	const pathPatterns = optionalStringArray(value.path_regex, "path_regex");
	const pathRegexes = pathPatterns?.map((pattern) => new RegExp(`^(?:${pattern})$`));
	const headers = Object.fromEntries(
		Object.entries(value.add_header).map(([header, headerValue]) => {
			const expandedValue = substituteEnvironment(headerValue as string, env);
			if (!/^[!#$%&'*+.^_`|~0-9A-Za-z-]+$/.test(header) || /[\r\n]/.test(expandedValue)) {
				throw new Error(`${name}: invalid header name or value`);
			}
			return [header, expandedValue];
		}),
	);

	return {
		name,
		defaultEnable: value.default_enable === true,
		hostPattern,
		hostMatcher: new Minimatch(hostPattern, { nocase: true }),
		methods: methods ? new Set(methods) : undefined,
		pathRegexes,
		addHeaders: headers,
	};
}

/** Expand environment variables once while compiling the configuration. */
export function parseProxyConfig(source: string, env: NodeJS.ProcessEnv = process.env): CompiledProxyRule[] {
	const document = parseYaml(source) as unknown;
	if (!isRecord(document) || !Array.isArray(document.rules)) {
		throw new Error("rules must be an array");
	}
	return document.rules.map((rule, index) => parseRule(rule, index, env));
}

/** Load files from lowest to highest priority (base, then local). */
export async function loadProxyConfig(paths: readonly string[]): Promise<ProxyConfigLoadResult> {
	const loaded: CompiledProxyRule[][] = [];
	for (const path of paths) {
		let source: string;
		try {
			source = await readFile(path, "utf8");
		} catch (error) {
			if (error instanceof Error && "code" in error && error.code === "ENOENT") continue;
			return { rules: [], warning: `HTTP proxy disabled: unreadable configuration at ${path}` };
		}
		try {
			loaded.push(parseProxyConfig(source));
		} catch {
			return { rules: [], warning: `HTTP proxy disabled: invalid configuration at ${path}` };
		}
	}
	if (loaded.length === 0) {
		return { rules: [], warning: `HTTP proxy disabled: configuration file not found at ${paths.join(" or ")}` };
	}

	return { rules: loaded.reverse().flat() };
}

export interface ProxyRequestParts {
	method: string;
	hostname: string;
	pathname: string;
}

export function proxyRuleMatches(rule: CompiledProxyRule, request: ProxyRequestParts): boolean {
	if (!rule.hostMatcher.match(request.hostname)) return false;
	if (rule.methods && !rule.methods.has(request.method.toUpperCase())) return false;
	if (rule.pathRegexes && !rule.pathRegexes.some((regex) => regex.test(request.pathname))) return false;
	return true;
}
