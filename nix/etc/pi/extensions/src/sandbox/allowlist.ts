import { type Dirent } from "node:fs";
import { readdir, realpath } from "node:fs/promises";
import { basename, dirname, join, sep } from "node:path";
import { normalizePath } from "./utils.ts";

export type AllowMode = "rw" | "ro";

export interface AllowEntry {
	path: string; // absolute, normalized
	mode: AllowMode;
}

/** True if target equals entryPath or lives underneath it. */
export function pathCovers(entryPath: string, target: string): boolean {
	return (
		target === entryPath ||
		target.startsWith(entryPath.endsWith(sep) ? entryPath : entryPath + sep)
	);
}

/**
 * Resolve symlinks in p, even when (parts of) p do not exist yet, by
 * resolving the nearest existing ancestor and re-appending the remainder.
 *
 * The file tools run in the unsandboxed pi process, so the tool_call gate
 * must check the resolved path - otherwise a symlink inside an allowed
 * directory could point anywhere on the host filesystem.
 */
export async function resolveExistingPath(p: string): Promise<string> {
	try {
		return await realpath(p);
	} catch {
		const parent = dirname(p);
		if (parent === p) return p;
		return join(await resolveExistingPath(parent), basename(p));
	}
}

/**
 * Collect all --sandbox-rw / --sandbox-ro occurrences from argv, in order.
 * Supports both --flag value and --flag=value; stops at a standalone --.
 */
export function parseSandboxFlags(argv: string[]): AllowEntry[] {
	const entries: AllowEntry[] = [];
	for (let i = 0; i < argv.length; i++) {
		const arg = argv[i];
		if (arg === "--") break;
		const match = arg.match(/^--sandbox-(rw|ro)(?:=(.*))?$/s);
		if (!match) continue;
		let value = match[2];
		if (value === undefined) {
			const next = argv[i + 1];
			if (next !== undefined && !next.startsWith("-") && !next.startsWith("@")) {
				value = next;
				i++;
			}
		}
		if (value !== undefined && value !== "") {
			entries.push({ path: value, mode: match[1] as AllowMode });
		}
	}
	return entries;
}

const MAX_COMPLETIONS = 100;

/** Complete a typed path prefix for /sandbox rw and /sandbox ro. */
export async function completePathArg(pathPrefix: string, cwd: string): Promise<string[]> {
	const slashIdx = pathPrefix.lastIndexOf("/");
	const typedDir = slashIdx >= 0 ? pathPrefix.slice(0, slashIdx + 1) : "";
	const base = slashIdx >= 0 ? pathPrefix.slice(slashIdx + 1) : pathPrefix;
	const fsDir = typedDir === "" ? cwd : normalizePath(typedDir, cwd);

	let entries: Dirent[];
	try {
		entries = await readdir(fsDir, { withFileTypes: true });
	} catch {
		return [];
	}

	return entries
		.filter((e) => {
			// Like bash: dotfiles are completed only when the prefix includes the dot.
			if (!base.startsWith(".") && e.name.startsWith(".")) return false;
			return e.name.startsWith(base);
		})
		.sort((a, b) =>
			Number(b.isDirectory()) - Number(a.isDirectory()) || a.name.localeCompare(b.name),
		)
		.slice(0, MAX_COMPLETIONS)
		.map((e) => `${typedDir}${e.name}${e.isDirectory() ? sep : ""}`);
}
