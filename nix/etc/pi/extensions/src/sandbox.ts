/**
 * Sandbox Extension
 *
 * Per-session filesystem allowlist enforced via:
 * 1. A `tool_call` hook that blocks read/edit/write/grep/find/ls when the
 *    target path is not covered by the allowlist.
 * 2. An overridden `bash` tool that runs every command over SSH against a
 *    persistent dropbear server inside a single bwrap sandbox, bind-mounting
 *    only allowlisted paths writable (`--bind-try`) or read-only
 *    (`--ro-bind-try`) on top of BWRAP_BASE_ARGS. Because all commands share
 *    one sandbox, state such as mounts and background processes persists
 *    between commands.
 *
 * The SSH server is started on session start and restarted whenever the
 * allowlist changes or the session tree is navigated (both reset all sandbox
 * state; a notice is shown when this happens). It is stopped on session
 * shutdown, and `--die-with-parent` covers pi exiting unexpectedly.
 *
 * Commands:
 * - `/sandbox`            - show server state and current allowlist
 * - `/sandbox rw <path>`  - allow read-write access to a file or directory
 * - `/sandbox ro <path>`  - allow read-only access to a file or directory
 * - `/sandbox clear`      - clear the allowlist
 * - `/sandbox restart`    - restart the sandbox SSH server
 * - `/proxy list`         - list HTTP proxy rules, states and hit counts
 * - `/proxy enable <name>` - enable a rule and persist it in the session
 * - `/proxy clear`        - clear all manually enabled rules
 *
 * When sandbox-http-proxy.yaml and/or sandbox-http-proxy.local.yaml in the
 * agent dir contain rules, each sandbox also gets an authenticated HTTP(S)
 * MITM proxy. Its credentials and CA bundle are
 * injected into the remote environment; direct network access is unchanged.
 *
 * CLI flags (repeatable, process-scoped, not persisted in the session):
 * - `--sandbox-rw <path>` / `--sandbox-rw=<path>`
 * - `--sandbox-ro <path>` / `--sandbox-ro=<path>`
 *
 * pi's own arg parser is last-wins for repeated flags, so these are parsed
 * from process.argv directly (scanning stops at a standalone `--`).
 *
 * The allowlist is stored in the session as a custom entry
 * (`sandbox-allowlist`), so it is restored when the session is
 * loaded/resumed. Custom entries do NOT participate in LLM context; they
 * are only rendered in the TUI (see registerEntryRenderer below).
 *
 * DEFAULT_ALLOW_ENTRIES (below) are always in effect on top of the session
 * allowlist and are not persisted.
 *
 * Other extensions can run commands inside the same sandbox via the
 * exported buildSandboxedCommand():
 *   import { buildSandboxedCommand } from "./sandbox.ts";
 *
 * Note: pi loads every extension with a FRESH jiti instance
 * (moduleCache: false in the extension loader), so each extension importing
 * this file gets its own copy of all module-level state. The only things
 * shared between those copies are process-wide: globalThis and process.env.
 * The SSH server is a process-wide resource and therefore lives on
 * globalThis (keyed by Symbol.for, see SandboxServerManager below); the allowlist
 * is session-scoped and lives inside the factory closure.
 */

import { type ChildProcess, execFile, spawn } from "node:child_process";
import { randomBytes } from "node:crypto";
import { once } from "node:events";
import { readlinkSync } from "node:fs";
import { chmod, copyFile, mkdtemp, rm, stat } from "node:fs/promises";
import { type AddressInfo, createConnection, createServer } from "node:net";
import { homedir } from "node:os";
import { join, resolve } from "node:path";
import { setTimeout as sleep } from "node:timers/promises";
import { promisify } from "node:util";
import {
	type BashOperations,
	type ExtensionAPI,
	type ExtensionContext,
	createBashToolDefinition,
	createLocalBashOperations,
	getAgentDir,
} from "@earendil-works/pi-coding-agent";
import { Box, Text } from "@earendil-works/pi-tui";
import {
	type AllowEntry,
	type AllowMode,
	completePathArg,
	parseSandboxFlags,
	pathCovers,
	resolveExistingPath,
} from "./sandbox/allowlist.ts";
import { loadProxyConfig } from "./sandbox/proxy-config.ts";
import { SandboxProxyServer, type ProxyServerOptions } from "./sandbox/proxy-server.ts";
import { normalizePath, shellQuote } from "./sandbox/utils.ts";

// ---------------------------------------------------------------------------
// Configuration (stateless, shared across instances)
// ---------------------------------------------------------------------------

/**
 * Base bwrap arguments applied to the sandbox SSH server. Allowlist binds are
 * appended after these. Modify as needed.
 */
const BWRAP_BASE_ARGS: string[] = [
	"--die-with-parent",
	"--unshare-user", "--uid", "0", "--gid", "0", "--cap-add", "ALL",
	"--unshare-pid",

	"--dev", "/dev",
	"--dev-bind", "/dev/fuse", "/dev/fuse",
	"--dev-bind", "/dev/net/tun", "/dev/net/tun",
	"--proc", "/proc",
	"--die-with-parent",

	"--tmpfs", "/home",
	"--tmpfs", "/root",
];

// /etc/resolv.conf is usually a symlink (e.g. to /etc/systemd or a nix store
// path); bind the real target so DNS works inside the sandbox. The link target
// may be relative (resolved against /etc); fall back to the plain path where
// it is not a symlink.
const RESOLVCONF_REALPATH = (() => {
	try {
		return resolve("/etc", readlinkSync("/etc/resolv.conf"));
	} catch {
		return "/etc/resolv.conf";
	}
})();

/**
 * Default allow entries, always in effect. These are NOT persisted in the
 * session; session entries with the same path override them.
 */
const DEFAULT_ALLOW_ENTRIES: AllowEntry[] = [
	{ path: "/usr", mode: "ro" },
	{ path: "/etc", mode: "ro" },
	{ path: RESOLVCONF_REALPATH, mode: "ro" },
	{ path: "/bin", mode: "ro" },
	{ path: "/sbin", mode: "ro" },
	{ path: "/lib", mode: "ro" },
	{ path: "/lib64", mode: "ro" },
	{ path: "/nix", mode: "ro" },
	{ path: "/var/nix", mode: "ro" },
	{ path: "/pi/src", mode: "ro" },
	{ path: "/pi/agent/skills", mode: "ro" },
	{ path: "/pi/agent/extensions", mode: "ro" },

	{ path: "/tmp", mode: "rw" },
	{ path: "/var/run/docker.sock", mode: "rw" },

	{ path: `${homedir()}/Code`, mode: "ro" },
	{ path: `${homedir()}/work`, mode: "ro" },
	{ path: `${homedir()}/tmp`, mode: "rw" },
	{ path: `${homedir()}/agent-workspace`, mode: "rw" },  // should not allow list. enforced by ~/agent-workspace permission itself

	{ path: `${homedir()}/.aliyun`, mode: "rw" },  // uses External to get sts, so it's ok
	{ path: `${homedir()}/.cache`, mode: "rw" },
	{ path: `${homedir()}/.local/share/uv`, mode: "rw" },
	{ path: `${homedir()}/.local/share/agents`, mode: "rw" },
	{ path: `${homedir()}/.agents`, mode: "rw" },
	{ path: `${homedir()}/.profile.agents`, mode: "ro" },
	{ path: `${homedir()}/.npm`, mode: "rw" },
	{ path: `${homedir()}/.npm-packages`, mode: "rw" },
	{ path: `${homedir()}/.cargo`, mode: "rw" },
	{ path: `${homedir()}/.rustup`, mode: "rw" },
	{ path: `${homedir()}/.gyro`, mode: "rw" },
	{ path: `${homedir()}/.docker`, mode: "rw" },
	{ path: `${homedir()}/.lark-cli`, mode: "rw" },
	{ path: `${homedir()}/.local/share/lark-cli`, mode: "rw" },
	{ path: `${homedir()}/go`, mode: "rw" },

	{ path: `${homedir()}/.local/state`, mode: "ro" },
	{ path: `${homedir()}/.local/bin`, mode: "ro" },
	{ path: `${homedir()}/.nix-profile`, mode: "ro" },
	{ path: `${homedir()}/.nix-defexpr`, mode: "ro" },
	{ path: `${homedir()}/.nix-channels`, mode: "ro" },

	...(process.env.EMACS_SAFESERVER_SOCKET ? [{
		path: process.env.EMACS_SAFESERVER_SOCKET, mode: "ro",
	} as AllowEntry] : [])
];

/**
 * Subdirectories that are bind-mounted read-only on top of any rw entry
 * (e.g. to keep VCS metadata out of the agent's reach).
 */
const PROTECTED_SUBDIRS = [".jj"];

const CUSTOM_TYPE = "sandbox-allowlist";
const PROXY_CUSTOM_TYPE = "sandbox-proxy-enabled-rules";
const PROXY_CONFIG_FILENAME = "sandbox-http-proxy.yaml";
const PROXY_LOCAL_CONFIG_FILENAME = "sandbox-http-proxy.local.yaml";

interface SandboxProxyOptions extends ProxyServerOptions {
	onWarning: (message: string) => void;
}

// ---------------------------------------------------------------------------
// Pure helpers (stateless)
// ---------------------------------------------------------------------------

// ---------------------------------------------------------------------------
// Sandboxed SSH server (dropbear inside bwrap)
// ---------------------------------------------------------------------------

const execFileAsync = promisify(execFile);

/** Mount point for the runtime dir inside the sandbox. */
const DROPBEAR_DIR = "/.dropbear";
const HOSTKEY_FILENAME = "ed25519.key";
const CLIENT_KEY_FILENAME = "ed25519.openssh.key";
const SERVER_START_TIMEOUT_MS = 5000;

function findAvailablePort(): Promise<number> {
	return new Promise((resolvePort) => {
		const server = createServer();
		server.once("listening", () => {
			const { port } = server.address() as AddressInfo;
			server.close(() => resolvePort(port));
		});
		server.listen(0, "127.0.0.1");
	});
}

/** Probe a TCP port; resolves false instead of rejecting on refusal. */
function probePort(port: number): Promise<boolean> {
	return new Promise((resolveProbe) => {
		const socket = createConnection({ port, host: "127.0.0.1" });
		socket.once("connect", () => {
			socket.destroy();
			resolveProbe(true);
		});
		socket.once("error", () => {
			socket.destroy();
			resolveProbe(false);
		});
	});
}

/**
 * A persistent SSH (dropbear) server running inside one bwrap sandbox.
 * All bash commands are executed over SSH against this server, so sandbox
 * state persists between commands.
 */
class SSHServer {
	private constructor(
		private readonly proc: ChildProcess,
		private readonly runtimeDir: string,
		readonly port: number,
		readonly proxy: SandboxProxyServer | null,
	) {}

	ready(): boolean {
		return this.proc.exitCode === null && this.proc.signalCode === null;
	}

	applyProxyEnvironment(env: NodeJS.ProcessEnv): void {
		if (this.proxy) Object.assign(env, this.proxy.getEnvironment());
	}

	async stop(): Promise<void> {
		if (this.ready()) {
			this.proc.kill();
			await once(this.proc, "close");
		}
		await this.proxy?.stop().catch(() => {});
		await rm(this.runtimeDir, { force: true, recursive: true });
	}

	/**
	 * bwrap arguments for the sandbox: BWRAP_BASE_ARGS plus a bind per
	 * allowlist entry, sorted by path so that parent directories are always
	 * bound before nested entries (a bind mounts over whatever was mounted
	 * at that path).
	 */
	private static async buildBwrapArgs(entries: AllowEntry[], cwd: string): Promise<string[]> {
		const args = [...BWRAP_BASE_ARGS];
		const sorted = [...entries].sort((a, b) => (a.path < b.path ? -1 : a.path > b.path ? 1 : 0));
		for (const entry of sorted) {
			if (entry.mode === "rw") {
				args.push("--bind-try", entry.path, entry.path);
				// --ro-bind-try tolerates a missing source (ENOENT), but bwrap
				// aborts entirely when a path component is not a directory
				// (ENOTDIR). So only add the protected-subdir binds when the entry
				// itself is a directory (or missing, which -try skips).
				let isDir = true;
				try {
					isDir = (await stat(entry.path)).isDirectory();
				} catch {}
				if (isDir) {
					for (const sub of PROTECTED_SUBDIRS) {
						args.push("--ro-bind-try", join(entry.path, sub), join(entry.path, sub));
					}
				}
			} else {
				args.push("--ro-bind-try", entry.path, entry.path);
			}
		}
		args.push("--chdir", cwd);
		return args;
	}

	/**
	 * Local command line that connects to the server and runs payload as a
	 * script fed to the remote shell over ssh stdin (`bash -s`), embedded as
	 * a quoted heredoc.
	 *
	 * Passing the payload inline as the remote command string is not possible:
	 * dropbear rejects remote command strings longer than MAX_CMD_LEN (9000
	 * bytes, src/sysoptions.h) by dropping the whole connection, and the
	 * payload (env exports + user command) can easily exceed that. Channel
	 * stdin is streamed and has no such limit; the ceiling is instead the
	 * local MAX_ARG_STRLEN (128KB) for the single `sh -c` argument the
	 * returned command line becomes.
	 */
	buildCommand(payload: string): string {
		const args = [
			"ssh",
			"-q",
			"-F", "/dev/null", // ignore user/host ssh config
			"-o", "BatchMode=yes",
			"-o", "StrictHostKeyChecking=no",
			"-o", "UserKnownHostsFile=/dev/null",
			"-o", "IdentitiesOnly=yes",
			"-i", join(this.runtimeDir, CLIENT_KEY_FILENAME),
			"-p", String(this.port),
			"root@127.0.0.1",
		];
		// always use `bash`. by default it uses /bin/sh. `-s` reads the script
		// (env exports + cd + user command, see buildRemotePayload) from stdin.
		// Note: with `bash -s`, a user command that itself reads stdin consumes
		// the remainder of the script (standard `bash -s` semantics); redirect
		// such commands from /dev/null.
		const cmd = "exec bash -s";
		const sshCmd = [...args, cmd].map(shellQuote).join(" ");
		// Quoted heredoc: the payload is literal (no expansion). The random
		// delimiter makes collision with a payload line practically impossible.
		const delim = `PI_SANDBOX_EOF_${randomBytes(6).toString("hex")}`;
		return `exec ${sshCmd} << '${delim}'\n${payload}\n${delim}`;
	}

	static async create(entries: AllowEntry[], cwd: string, proxyOptions?: SandboxProxyOptions): Promise<SSHServer> {
		const bwrapArgs = await SSHServer.buildBwrapArgs(entries, cwd);
		//  /pi-private is private to current process. see pi/run.sh
		const runtimeDir = await mkdtemp("/pi-private/sandbox-dropbear-");
		let proxy: SandboxProxyServer | null = null;
		try {
			// Throwaway keypair; the private key doubles as the server host key.
			const hostKey = join(runtimeDir, HOSTKEY_FILENAME);
			const clientKey = join(runtimeDir, CLIENT_KEY_FILENAME);
			await execFileAsync("dropbearkey", ["-t", "ed25519", "-f", hostKey]);
			await execFileAsync("dropbearconvert", ["dropbear", "openssh", hostKey, clientKey]);
			await copyFile(`${hostKey}.pub`, join(runtimeDir, "authorized_keys"));
			await chmod(runtimeDir, 0o700);
			await chmod(join(runtimeDir, "authorized_keys"), 0o600);

			if (proxyOptions && proxyOptions.rules.length > 0) {
				try {
					proxy = await SandboxProxyServer.create(runtimeDir, proxyOptions);
				} catch {
					proxyOptions.onWarning("HTTP proxy failed to start; sandbox will continue without it");
				}
			}

			const port = await findAvailablePort();
			const proc = spawn(
				"bwrap",
				[
					...bwrapArgs,
					"--bind", runtimeDir, DROPBEAR_DIR,
					"dropbear",
					"-r", `${DROPBEAR_DIR}/${HOSTKEY_FILENAME}`, // host key
					"-F", // foreground
					"-E", // log to stderr
					// NB: no "-e": the remote environment comes exclusively from
					// each command's payload (see buildRemotePayload), not from
					// the server's startup-time env.
					"-s", // pubkey auth only
					"-j", "-k", // disable local/remote port forwarding
					"-p", `127.0.0.1:${port}`, // listen on loopback only
					"-D", DROPBEAR_DIR, // authorized_keys directory
					"-K", "3", // keepalive seconds
				],
				{ stdio: ["ignore", "ignore", "pipe"] },
			);
			// Keep a stderr tail for startup diagnostics.
			let stderrTail = "";
			proc.stderr?.on("data", (chunk: Buffer) => {
				stderrTail = (stderrTail + chunk.toString()).slice(-2048);
			});
			await once(proc, "spawn");

			// Wait until the server accepts connections.
			const deadline = Date.now() + SERVER_START_TIMEOUT_MS;
			while (Date.now() < deadline) {
				if (proc.exitCode !== null) {
					throw new Error(
						`dropbear exited with code ${proc.exitCode}: ${stderrTail.trim()}`,
					);
				}
				if (await probePort(port)) {
					return new SSHServer(proc, runtimeDir, port, proxy);
				}
				await sleep(100);
			}
			proc.kill();
			throw new Error(
				`dropbear did not start listening within ${SERVER_START_TIMEOUT_MS}ms: ${stderrTail.trim()}`,
			);
		} catch (err) {
			await proxy?.stop().catch(() => {});
			await rm(runtimeDir, { force: true, recursive: true });
			throw err;
		}
	}
}

// ---------------------------------------------------------------------------
// Sandbox server state (shared via globalThis, see note in the file header)
// ---------------------------------------------------------------------------

const SERVER_STATE_KEY = Symbol.for("pi-sandbox-ssh-server");

/**
 * Owns the sandbox SSH server process and serializes its lifecycle
 * (start/stop/restart) so concurrent triggers cannot race.
 *
 * NOTE: one instance is shared by all jiti module copies via globalThis,
 * so methods must only touch instance fields, parameters and stateless
 * helpers - never one module copy's closure/module-level mutable state.
 */
class SandboxServerManager {
	server: SSHServer | null = null;
	/** Serializes start/stop so concurrent triggers cannot race. */
	private lifecycle: Promise<void> = Promise.resolve();

	/** Stop and forget the current server. Only call via `enqueue`. */
	private async stopLocked(): Promise<void> {
		const old = this.server;
		this.server = null;
		if (old) {
			await old.stop().catch(() => {});
		}
	}

	/** Run an operation after all previously queued lifecycle operations. */
	private enqueue(operation: () => Promise<void>): Promise<void> {
		const task = this.lifecycle.then(operation);
		this.lifecycle = task.catch(() => {});
		return task;
	}

	/** Restart the server with the given allowlist. Notifies the user either way. */
	restart(entries: AllowEntry[], cwd: string, ctx: ExtensionContext, reason: string, proxyOptions: SandboxProxyOptions): Promise<void> {
		return this.enqueue(async () => {
			await this.stopLocked();
			try {
				const server = await SSHServer.create(entries, cwd, proxyOptions);
				this.server = server;
				if (ctx.hasUI) {
					ctx.ui.notify(
						`🔒 Sandbox SSH server restarted (${reason}) on 127.0.0.1:${server.port}. Sandbox state (mounts, background processes) was reset.`,
						"info",
					);
				}
			} catch (err) {
				const message = err instanceof Error ? err.message : String(err);
				if (ctx.hasUI) {
					ctx.ui.notify(`Sandbox SSH server failed to start: ${message}`, "error");
				}
			}
		});
	}

	/** Stop the server. */
	stop(): Promise<void> {
		return this.enqueue(() => this.stopLocked());
	}

	/** The current server, once all pending lifecycle operations have settled. */
	async settled(): Promise<SSHServer | null> {
		await this.lifecycle;
		return this.server && this.server.ready() ? this.server : null;
	}
}

// The first module instance to evaluate this creates the manager; all other
// instances (this extension, extensions importing this file) reuse it.
const serverManager: SandboxServerManager = ((
	globalThis as Record<symbol, SandboxServerManager | undefined>
)[SERVER_STATE_KEY] ??= new SandboxServerManager());


const ENVVAR_WHITELIST_RE: RegExp = /^(TERM|GIT_CONFIG|NIX_|PI_|HOME|USER|PATH)/;
// Non-secret bootstrap configuration needed by stealth-provider.ts in subagent
// processes. Its API key is deliberately not forwarded; subagent.ts resolves
// the active model's credential and passes it via --api-key instead.
const ENVVAR_WHITELIST = new Set(["STEALTH_INTERNAL_MODEL_HOST"]);

/**
 * Script interpreted by the remote login shell for each command: set the
 * environment (dropbear is started without -e, so the payload is the
 * authoritative env source), then run the command from the requested cwd.
 */
function buildRemotePayload(command: string, cwd: string, env: NodeJS.ProcessEnv): string {
	const lines: string[] = [];
	for (let [key, value] of Object.entries(env)) {
		if (value === undefined) continue;
		lines.push(`export ${key}=${shellQuote(value)}`);
	}
	lines.push(`[ -f ~/.profile.agents ] && source ~/.profile.agents`);
	lines.push(`cd ${shellQuote(cwd)} || exit 1`);
	lines.push(command);
	return lines.join("\n");
}

/**
 * Build a POSIX shell command line that runs `command` (a raw command
 * string, or an argv array which is quoted) inside the sandbox SSH server,
 * in `cwd` and with `env` forwarded. Execute it via a shell (e.g. spawn
 * with shell: true); the remote command's exit code is preserved.
 *
 * Returns null when the sandbox server is not running (sandbox extension
 * inactive or startup failed). Exported for other extensions, which share
 * the server via globalThis (see the file header), e.g.
 * `import { buildSandboxedCommand } from "./sandbox.ts"`.
 *
 * The payload travels over ssh stdin via a quoted heredoc (see
 * SSHServer.buildCommand), so command size is NOT limited by dropbear's
 * MAX_CMD_LEN (9000 bytes); the ceiling is the local MAX_ARG_STRLEN (128KB).
 */
export async function buildSandboxedCommand(
	command: string | string[],
	cwd: string,
	env: NodeJS.ProcessEnv = process.env,
): Promise<string | null> {
	const server = await serverManager.settled();
	if (!server) return null;
	const commandLine = Array.isArray(command) ? command.map(shellQuote).join(" ") : command;
	const remoteEnv = Object.fromEntries(
		Object.entries(env).filter(
			([k, v]) => (ENVVAR_WHITELIST_RE.test(k) || ENVVAR_WHITELIST.has(k)) && v !== undefined,
		)
	);
	server.applyProxyEnvironment(remoteEnv);
	return server.buildCommand(buildRemotePayload(commandLine, cwd, remoteEnv));
}

// ---------------------------------------------------------------------------
// Extension
// ---------------------------------------------------------------------------

export default function (pi: ExtensionAPI) {
	// Skip inside subagent pi processes (see subagent.ts)
	if (process.env.PI_INSIDE_SUBAGENT) return;

	// Session-scoped state. Lives in the factory closure so each extension
	// instance gets its own copy even when pi reuses the cached module.
	let allowlist: AllowEntry[] = [];
	let manuallyEnabledProxyRules = new Set<string>();
	let sandboxGeneration = 0;

	const localCwd = process.cwd();

	// Session working directory, updated on session_start. Always allowed rw.
	let sessionCwd = localCwd;

	// Entries from --sandbox-rw / --sandbox-ro CLI flags: process-scoped, not
	// persisted. Session entries (/sandbox ...) override them per path.
	//
	// Values are parsed from process.argv instead of pi.getFlag() because pi's
	// CLI parser stores extension flags in a Map keyed by flag name (last-wins),
	// so `pi --sandbox-rw /a --sandbox-rw /b` would only expose /b. We need every
	// occurrence, hence the custom scan. The flags are still registered with
	// pi.registerFlag() below so they show up in --help.
	const flagEntries: AllowEntry[] = parseSandboxFlags(process.argv).map((e) => ({
		path: normalizePath(e.path, localCwd),
		mode: e.mode,
	}));

	/**
	 * Effective entries, lowest to highest precedence:
	 * built-in defaults (including the session cwd as rw) < CLI flag entries
	 * < session entries. Entries with the same path override lower layers, so
	 * the cwd default can be downgraded to ro via a flag or /sandbox command.
	 */
	function effectiveAllowlist(): AllowEntry[] {
		const sessionPaths = new Set(allowlist.map((e) => e.path));
		const flagPaths = new Set(flagEntries.map((e) => e.path));
		const defaults: AllowEntry[] = [
			...DEFAULT_ALLOW_ENTRIES,
			{ path: sessionCwd, mode: "rw" },
		];
		return [
			...defaults.filter((e) => !sessionPaths.has(e.path) && !flagPaths.has(e.path)),
			...flagEntries.filter((e) => !sessionPaths.has(e.path)),
			...allowlist,
		];
	}

	/** Longest-prefix match: returns the most specific entry covering target. */
	function findCoveringEntry(target: string): AllowEntry | undefined {
		let best: AllowEntry | undefined;
		for (const entry of effectiveAllowlist()) {
			if (pathCovers(entry.path, target)) {
				if (!best || entry.path.length > best.path.length) {
					best = entry;
				}
			}
		}
		return best;
	}

	function renderAllowlistEntries(list: AllowEntry[]): string {
		if (list.length === 0) {
			return "Sandbox allowlist is empty.";
		}
		const lines = list.map((e) => `  ${e.mode} ${e.path}`);
		return `Sandbox allowlist:\n${lines.join("\n")}`;
	}

	function renderStatus(): string {
		const server = serverManager.server;
		const serverLine =
			server && server.ready() ? `running on 127.0.0.1:${server.port}` : "not running";
		const defaults = [
			...DEFAULT_ALLOW_ENTRIES.map((e) => `  ${e.mode} ${e.path}`),
			`  rw ${sessionCwd} (session cwd)`,
		].join("\n");
		const flags =
			flagEntries.length > 0
				? `\n\nFrom CLI flags (not stored in session):\n${flagEntries.map((e) => `  ${e.mode} ${e.path}`).join("\n")}`
				: "";
		return `SSH server: ${serverLine}\n\nBuilt-in defaults (not stored in session):\n${defaults}${flags}\n\n${renderAllowlistEntries(allowlist)}`;
	}

	// -- Sandboxed bash ---------------------------------------------------------
	// All commands run over SSH against the persistent sandbox server, so
	// sandbox state (mounts, background processes) persists between commands.
	// pi's built-in local shell backend handles spawn / kill-tree / timeout /
	// output streaming for the ssh client process; killing it closes the
	// channel, which makes dropbear kill the remote command.

	const localBashOps = createLocalBashOperations();

	const sandboxedBashOps: BashOperations = {
		exec: async (command, cwd, options) => {
			// The server is (re)started on session events, never here; this
			// only waits for any in-flight lifecycle operation to settle.
			const sandboxed = await buildSandboxedCommand(command, cwd, options.env);
			if (!sandboxed) {
				throw new Error(
					"Sandbox SSH server is not running. Check earlier notifications for startup errors, or run /sandbox restart.",
				);
			}
			return localBashOps.exec(sandboxed, cwd, options);
		},
	};

	const sandboxedBash = createBashToolDefinition(localCwd, { operations: sandboxedBashOps });

	// Run user-entered `!cmd` and `!!cmd` in the same sandbox. Returning
	// operations handles the event, so Pi never falls back to local execution.
	pi.on("user_bash", () => ({ operations: sandboxedBashOps }));

	function updateStatus(ctx: ExtensionContext) {
		if (!ctx.hasUI) return;
		const rw = allowlist.filter((e) => e.mode === "rw").length;
		const ro = allowlist.length - rw;
		ctx.ui.setStatus("sandbox", `🔒 sandbox: ${rw} rw, ${ro} ro`);
	}

	function updateProxyStatus(ctx: ExtensionContext) {
		if (!ctx.hasUI) return;
		const stats = serverManager.server?.proxy?.getStats();
		ctx.ui.setStatus(
			"proxy",
			stats ? `🌐 proxy: ${stats.enabledRules} rules, ${stats.matchedRequests} hits` : undefined,
		);
	}

	/**
	 * Persist the current allowlist into the session as a custom entry.
	 * Custom entries do NOT participate in LLM context (unlike custom
	 * messages created with pi.sendMessage); they are TUI-only.
	 */
	function persistAllowlist() {
		pi.appendEntry(CUSTOM_TYPE, { allowlist: allowlist.map((e) => ({ ...e })) });
	}

	function persistProxyRules() {
		pi.appendEntry(PROXY_CUSTOM_TYPE, { enabledRules: [...manuallyEnabledProxyRules] });
	}

	// Render persisted allowlist entries in the TUI chat transcript.
	pi.registerEntryRenderer(CUSTOM_TYPE, (entry, _options, theme) => {
		const list = (entry.data as { allowlist?: AllowEntry[] } | undefined)?.allowlist ?? [];
		const box = new Box(1, 0, (text) => theme.bg("customMessageBg", text));
		box.addChild(new Text(theme.fg("dim", renderAllowlistEntries(list))));
		return box;
	});

	pi.registerEntryRenderer(PROXY_CUSTOM_TYPE, (entry, _options, theme) => {
		const data = entry.data as { enabledRules?: unknown } | undefined;
		const names = Array.isArray(data?.enabledRules)
			? data.enabledRules.filter((name): name is string => typeof name === "string")
			: [];
		const box = new Box(1, 0, (text) => theme.bg("customMessageBg", text));
		box.addChild(new Text(theme.fg("dim", `Manually enabled proxy rules: ${names.join(", ") || "none"}`)));
		return box;
	});

	// -- Restore session state --------------------------------------------------

	/** Rebuild in-memory state from the current branch's persisted entries. */
	function restoreFromBranch(ctx: ExtensionContext) {
		sessionCwd = ctx.cwd;
		allowlist = [];
		manuallyEnabledProxyRules = new Set();
		for (const entry of ctx.sessionManager.getBranch()) {
			if (entry.type !== "custom") continue;
			const e = entry as {
				customType?: string;
				data?: { allowlist?: AllowEntry[]; enabledRules?: unknown };
			};
			if (e.customType === CUSTOM_TYPE) {
				const saved = e.data?.allowlist;
				if (Array.isArray(saved)) {
					allowlist = saved.filter(
						(item) =>
							item &&
							typeof item.path === "string" &&
							(item.mode === "rw" || item.mode === "ro"),
					);
				}
			} else if (e.customType === PROXY_CUSTOM_TYPE && Array.isArray(e.data?.enabledRules)) {
				manuallyEnabledProxyRules = new Set(
					e.data.enabledRules.filter((name): name is string => typeof name === "string"),
				);
			}
		}
		updateStatus(ctx);
		updateProxyStatus(ctx);
	}

	async function restartSandbox(ctx: ExtensionContext, reason: string) {
		const generation = ++sandboxGeneration;
		const agentDir = getAgentDir();
		const config = await loadProxyConfig([
			join(agentDir, PROXY_CONFIG_FILENAME),
			join(agentDir, PROXY_LOCAL_CONFIG_FILENAME),
		]);
		if (config.warning && ctx.hasUI) ctx.ui.notify(config.warning, "warning");
		await serverManager.restart(effectiveAllowlist(), sessionCwd, ctx, reason, {
			rules: config.rules,
			manuallyEnabled: manuallyEnabledProxyRules,
			onStatsChanged: () => {
				if (generation === sandboxGeneration) updateProxyStatus(ctx);
			},
			onWarning: (message) => {
				if (generation === sandboxGeneration && ctx.hasUI) ctx.ui.notify(message, "warning");
			},
		});
		updateProxyStatus(ctx);
	}

	// The server restarts on every session start / tree navigation, resetting
	// all sandbox state (mounts, background processes, ...).
	pi.on("session_start", async (_event, ctx) => {
		restoreFromBranch(ctx);
		await restartSandbox(ctx, "session started");
	});
	pi.on("session_tree", async (_event, ctx) => {
		restoreFromBranch(ctx);
		await restartSandbox(ctx, "session branch changed");
	});
	pi.on("session_shutdown", async () => {
		sandboxGeneration++;
		await serverManager.stop();
	});

	// -- Block file tools outside the allowlist --------------------------------

	const READ_TOOLS = new Set(["read", "grep", "find", "ls"]);
	const WRITE_TOOLS = new Set(["edit", "write"]);

	pi.on("tool_call", async (event, ctx) => {
		const toolName = event.toolName;
		const needsWrite = WRITE_TOOLS.has(toolName);
		if (!needsWrite && !READ_TOOLS.has(toolName)) return undefined;

		const input = event.input as { path?: string };
		// Check the symlink-resolved path: the file tools run unsandboxed, so
		// a symlink inside an allowed directory must not grant access to its
		// target outside the allowlist.
		const target = await resolveExistingPath(normalizePath(input.path ?? ".", ctx.cwd));
		const entry = findCoveringEntry(target);

		if (entry && (!needsWrite || entry.mode === "rw")) {
			return undefined; // allowed
		}

		const reason = entry
			? `Sandbox: "${target}" is read-only for this session.`
			: `Sandbox: "${target}" is not allowed to access for this session.`;
		return { block: true, reason };
	});

	// -- CLI flags (registered for --help; values are read from process.argv) --

	pi.registerFlag("sandbox-rw", {
		description: "Allow read-write access to a path (repeatable)",
		type: "string",
	});
	pi.registerFlag("sandbox-ro", {
		description: "Allow read-only access to a path (repeatable)",
		type: "string",
	});

	// -- Override bash with sandboxed execution --------------------------------

	pi.registerTool({
		...sandboxedBash,
		// label: "bash (sandbox)",
		// promptGuidelines: [
		// 	...(sandboxedBash.promptGuidelines ?? []),
		// 	"Each bash command runs inside a persistent sandbox",
		// ],
	});

	// -- /sandbox command -------------------------------------------------------

	pi.registerCommand("sandbox", {
		description: "Manage sandbox allowlist: /sandbox [rw|ro <path> | clear | restart]",
		getArgumentCompletions: async (prefix) => {
			// Completing the subcommand itself (no whitespace typed yet).
			if (!/\s/.test(prefix)) {
				const subs = ["rw", "ro", "clear", "restart"].filter((s) => s.startsWith(prefix));
				return subs.length > 0 ? subs.map((s) => ({ value: s, label: s })) : null;
			}

			// Completing the path after "rw " / "ro ". Completion values replace
			// the whole argument text, so they must include the subcommand.
			const match = prefix.match(/^(rw|ro)\s+(.*)$/s);
			if (!match) return null;

			const completions = await completePathArg(match[2], localCwd);
			if (completions.length === 0) return null;
			return completions.map((p) => ({ value: `${match[1]} ${p}`, label: p }));
		},
		handler: async (args, ctx) => {
			const trimmed = args.trim();

			if (!trimmed) {
				ctx.ui.notify(renderStatus(), "info");
				return;
			}

			if (trimmed === "clear") {
				allowlist = [];
				persistAllowlist();
				updateStatus(ctx);
				ctx.ui.notify("Sandbox allowlist cleared", "info");
				await restartSandbox(ctx, "allowlist updated");
				return;
			}

			if (trimmed === "restart") {
				await restartSandbox(ctx, "manual restart");
				return;
			}

			const match = trimmed.match(/^(rw|ro)\s+(.+)$/s);
			if (!match) {
				ctx.ui.notify("Usage: /sandbox [rw|ro <path> | clear | restart]", "error");
				return;
			}

			const mode = match[1] as AllowMode;
			const target = normalizePath(match[2], ctx.cwd);

			allowlist = [...allowlist.filter((e) => e.path !== target), { path: target, mode }];
			persistAllowlist();
			updateStatus(ctx);
			ctx.ui.notify(`Sandbox: added ${mode} ${target}`, "info");
			await restartSandbox(ctx, "allowlist updated");
		},
	});

	// -- /proxy command ---------------------------------------------------------

	pi.registerCommand("proxy", {
		description: "Manage HTTP proxy rules: /proxy [list | enable <name> | clear]",
		getArgumentCompletions: async (prefix) => {
			if (!/\s/.test(prefix)) {
				const subs = ["list", "enable", "clear"].filter((sub) => sub.startsWith(prefix));
				return subs.length > 0 ? subs.map((sub) => ({ value: sub, label: sub })) : null;
			}
			const match = prefix.match(/^enable\s+(\S*)$/);
			if (!match) return null;
			const server = await serverManager.settled();
			if (!server?.proxy) return null;
			return server.proxy.getRuleStatuses()
				.filter((rule) => !rule.enabled && rule.name.startsWith(match[1]))
				.map((rule) => ({ value: `enable ${rule.name}`, label: rule.name }));
		},
		handler: async (args, ctx) => {
			const trimmed = args.trim();
			const server = await serverManager.settled();
			const proxy = server?.proxy;

			if (!trimmed || trimmed === "list") {
				if (!proxy) {
					ctx.ui.notify("HTTP proxy is not active; check the configuration warning above", "warning");
					return;
				}
				const rules = proxy.getRuleStatuses();
				const theme = ctx.ui.theme;
				const lines = rules.map((rule) => {
					const icon = rule.enabled ? theme.fg("success", "✓") : theme.fg("dim", "✗");
					const name = rule.enabled
						? theme.fg("accent", theme.bold(rule.name))
						: theme.fg("dim", rule.name);
					const state = rule.enabled
						? theme.fg("success", `enabled · ${rule.enabledBy}`)
						: theme.fg("dim", "disabled");
					const hits = rule.hits > 0
						? theme.fg("accent", `${rule.hits} hits`)
						: theme.fg("dim", "0 hits");
					const methodPaths = rule.methodPathPatterns?.map(
						(pattern) => `\n  ${theme.fg("dim", "match")} ${pattern}`,
					).join("") ?? "";
					return `${icon} ${name}  ${state}  ${hits}\n  ${theme.fg("dim", "host ")} ${rule.hostPattern}${methodPaths}`;
				});
				const enabledCount = rules.filter((rule) => rule.enabled).length;
				const hitCount = rules.reduce((total, rule) => total + rule.hits, 0);
				const header = theme.fg("accent", theme.bold("HTTP proxy rules"))
					+ theme.fg("dim", `  ${enabledCount}/${rules.length} enabled · ${hitCount} hits`);
				ctx.ui.notify(rules.length > 0 ? `${header}\n\n${lines.join("\n\n")}` : "No proxy rules configured", "info");
				return;
			}

			if (trimmed === "clear") {
				proxy?.clearManualRules();
				manuallyEnabledProxyRules.clear();
				persistProxyRules();
				updateProxyStatus(ctx);
				ctx.ui.notify("Manually enabled proxy rules cleared", "info");
				return;
			}

			const match = trimmed.match(/^enable\s+(\S+)$/);
			if (!match) {
				ctx.ui.notify("Usage: /proxy [list | enable <name> | clear]", "error");
				return;
			}
			if (!proxy) {
				ctx.ui.notify("HTTP proxy is not active; check the configuration warning above", "error");
				return;
			}

			const result = proxy.enableRule(match[1]);
			if (result === "not-found") {
				ctx.ui.notify(`Unknown proxy rule: ${match[1]}`, "error");
				return;
			}
			if (result === "already-enabled") {
				ctx.ui.notify(`Proxy rule already enabled: ${match[1]}`, "info");
				return;
			}

			manuallyEnabledProxyRules.add(match[1]);
			persistProxyRules();
			updateProxyStatus(ctx);
			ctx.ui.notify(`Proxy rule enabled: ${match[1]}`, "info");
		},
	});
}
