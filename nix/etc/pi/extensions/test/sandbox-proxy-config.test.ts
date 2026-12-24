import assert from "node:assert/strict";
import { mkdtemp, rm, writeFile } from "node:fs/promises";
import { tmpdir } from "node:os";
import { join } from "node:path";
import test from "node:test";
import { loadProxyConfig, parseProxyConfig, proxyRuleMatches } from "../src/sandbox/proxy-config.ts";

const rules = parseProxyConfig(`
rules:
  - name: github-readonly
    default_enable: true
    host: api.github.com
    method_path_regex:
      - "(?:GET|HEAD) /repos/xxx/yyy"
      - "(?:GET|HEAD) /repos/xxx/zzz"
    add_header:
      Authorization: Bearer test
  - name: gitlab-readwrite
    host: "*.gitlab.internal.example"
    add_header:
      x-api-key: foo
`);

test("parses defaults and normalizes scalar/array matchers", () => {
	assert.equal(rules.length, 2);
	assert.equal(rules[0].defaultEnable, true);
	assert.equal(rules[1].defaultEnable, false);
	assert.equal(rules[0].methodPathRegexes!.length, 2);
	assert.match(rules[0].methodPathRegexes![0].source, /GET\|HEAD/);
});

test("matches host, method and full path, ignoring query", () => {
	assert.equal(proxyRuleMatches(rules[0], {
		method: "get",
		hostname: "API.GITHUB.COM",
		pathname: "/repos/xxx/yyy",
	}), true);
	assert.equal(proxyRuleMatches(rules[0], {
		method: "POST",
		hostname: "api.github.com",
		pathname: "/repos/xxx/yyy",
	}), false);
	assert.equal(proxyRuleMatches(rules[0], {
		method: "GET",
		hostname: "api.github.com",
		pathname: "/repos/xxx/yyy/other",
	}), false);
	assert.equal(proxyRuleMatches(rules[1], {
		method: "DELETE",
		hostname: "one.gitlab.internal.example",
		pathname: "/anything",
	}), true);
	assert.equal(proxyRuleMatches(rules[1], {
		method: "GET",
		hostname: "gitlab.internal.example",
		pathname: "/",
	}), false);
});

test("matches any host glob in a host array", () => {
	const [rule] = parseProxyConfig(`
rules:
  - name: multi-host
    host: ["*.github.com", "gitlab.internal.example"]
    add_header: {}
`);
	assert.equal(rule.hostPattern, "*.github.com,gitlab.internal.example");
	assert.equal(proxyRuleMatches(rule, {
		method: "GET",
		hostname: "api.github.com",
		pathname: "/",
	}), true);
	assert.equal(proxyRuleMatches(rule, {
		method: "GET",
		hostname: "gitlab.internal.example",
		pathname: "/",
	}), true);
	assert.equal(proxyRuleMatches(rule, {
		method: "GET",
		hostname: "example.com",
		pathname: "/",
	}), false);
});

test("expands environment variables once when loading header values", () => {
	const env = {
		XXX_TOKEN: "first-token",
		NESTED: "${XXX_TOKEN}",
	};
	const [rule] = parseProxyConfig(`
rules:
  - name: env-test
    host: example.com
    add_header:
      Authorization: "Bearer \${XXX_TOKEN}"
      x-missing: "prefix-\${MISSING_TOKEN}-suffix"
      x-nested: "\${NESTED}"
`, env);
	assert.equal(rule.addHeaders.Authorization, "Bearer first-token");
	assert.equal(rule.addHeaders["x-missing"], "prefix--suffix");
	assert.equal(rule.addHeaders["x-nested"], "${XXX_TOKEN}");

	env.XXX_TOKEN = "changed-after-load";
	assert.equal(rule.addHeaders.Authorization, "Bearer first-token");
});

test("evaluates trusted bash command substitutions in header values", () => {
	const [rule] = parseProxyConfig(`
rules:
  - name: shell-test
    host: github.com
    add_header:
      Authorization: 'Basic $(echo -n "x-access-token:\${GH_TOKEN}" | base64)'
`, { GH_TOKEN: "test-token" });
	const expected = Buffer.from("x-access-token:test-token").toString("base64");
	assert.equal(rule.addHeaders.Authorization, `Basic ${expected}`);
});

test("rejects header environment values containing newlines", () => {
	assert.throws(() => parseProxyConfig(`
rules:
  - name: env-test
    host: example.com
    add_header:
      Authorization: "Bearer \${XXX_TOKEN}"
`, { XXX_TOKEN: "bad\nvalue" }));
});

test("merges base and local files with local rules first", async () => {
	const dir = await mkdtemp(join(tmpdir(), "proxy-config-test-"));
	const basePath = join(dir, "sandbox-http-proxy.yaml");
	const localPath = join(dir, "sandbox-http-proxy.local.yaml");
	try {
		await writeFile(basePath, `
rules:
  - { name: shared, host: base.example, add_header: {} }
  - { name: base-only, host: base-only.example, add_header: {} }
`);
		await writeFile(localPath, `
rules:
  - { name: shared, host: local.example, add_header: {} }
  - { name: local-only, host: local-only.example, add_header: {} }
`);
		const merged = await loadProxyConfig([basePath, localPath]);
		assert.equal(merged.warning, undefined);
		assert.deepEqual(merged.rules.map((rule) => rule.name), ["shared", "local-only", "shared", "base-only"]);
		assert.equal(merged.rules[0].hostPattern, "local.example");
		assert.equal(merged.rules[2].hostPattern, "base.example");

		await rm(basePath);
		const localOnly = await loadProxyConfig([basePath, localPath]);
		assert.equal(localOnly.warning, undefined);
		assert.deepEqual(localOnly.rules.map((rule) => rule.name), ["shared", "local-only"]);
	} finally {
		await rm(dir, { recursive: true, force: true });
	}
});

test("returns an empty configuration with a warning when all files are missing", async () => {
	const dir = await mkdtemp(join(tmpdir(), "proxy-config-test-"));
	try {
		const result = await loadProxyConfig([
			join(dir, "sandbox-http-proxy.yaml"),
			join(dir, "sandbox-http-proxy.local.yaml"),
		]);
		assert.deepEqual(result.rules, []);
		assert.match(result.warning!, /configuration file not found/);
	} finally {
		await rm(dir, { recursive: true, force: true });
	}
});

test("accepts duplicate rule names", () => {
	const duplicateRules = parseProxyConfig(`
rules:
  - { name: same, host: example.com, add_header: {} }
  - { name: same, host: other.example, add_header: {} }
`);
	assert.deepEqual(duplicateRules.map((rule) => rule.name), ["same", "same"]);
});

test("rejects invalid structure and bad regular expressions", () => {
	assert.throws(() => parseProxyConfig("rules: nope"));
	assert.throws(() => parseProxyConfig(`
rules:
  - name: bad-regex
    host: example.com
    method_path_regex: "GET ["
    add_header: {}
`));
});
