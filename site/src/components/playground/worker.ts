/// <reference lib="webworker" />
// One run of the playground: compile the source with the wasm compiler, then run the
// JavaScript it gives. The page starts a new worker for every run and ends it when the
// next run starts or the run takes too long, so a program that never ends, or a compiler
// panic, takes nothing else down.
//
// Compiled programs are written for Node: `print` is `console.log`, the `file` module
// calls `require("fs")`, and a failed `?` at the top level calls `process.exit(1)`. Each
// gets a stand-in here: output goes back to the page, and files live in memory for the run.

import init, { compile } from '../../wasm/duckstruct_wasm.js';

export type Message =
	| { kind: 'stdout' | 'stderr' | 'warning' | 'error'; text: string }
	| { kind: 'exit'; code: number };

let exited = false;
const post = (m: Message) => {
	if (exited) return;
	if (m.kind === 'exit') exited = true;
	postMessage(m);
};

/** Render a value roughly as Node's console.log does, so output matches `ds` + `node`. */
function inspect(value: unknown, nested = false): string {
	if (typeof value === 'string') return nested ? `'${value.replace(/'/g, "\\'")}'` : value;
	if (Array.isArray(value)) {
		return value.length === 0 ? '[]' : `[ ${value.map((v) => inspect(v, true)).join(', ')} ]`;
	}
	if (typeof value === 'function') return `[Function: ${value.name || '(anonymous)'}]`;
	if (value !== null && typeof value === 'object') {
		const entries = Object.entries(value);
		if (entries.length === 0) return '{}';
		const key = (k: string) => (/^[A-Za-z_$][\w$]*$/.test(k) ? k : `'${k}'`);
		return `{ ${entries.map(([k, v]) => `${key(k)}: ${inspect(v, true)}`).join(', ')} }`;
	}
	return String(value);
}

const line = (args: unknown[]) => args.map((a) => inspect(a)).join(' ');

const console_ = {
	log: (...args: unknown[]) => post({ kind: 'stdout', text: line(args) }),
	info: (...args: unknown[]) => post({ kind: 'stdout', text: line(args) }),
	error: (...args: unknown[]) => post({ kind: 'stderr', text: line(args) }),
	warn: (...args: unknown[]) => post({ kind: 'stderr', text: line(args) }),
};

/** Thrown by `process.exit` to stop the program where it is. */
class Exit {
	constructor(readonly code: number) {}
}

// Files written during the run; reading anything else fails as Node would.
const files = new Map<string, string>();
const notFound = (path: string) =>
	Object.assign(new Error(`ENOENT: no such file or directory, open '${path}'`), { code: 'ENOENT' });
const readFileSync = (path: string) => {
	const text = files.get(String(path));
	if (text === undefined) throw notFound(path);
	return text;
};
const writeFileSync = (path: string, contents: string) => {
	files.set(String(path), String(contents));
};
const fs = {
	readFileSync,
	writeFileSync,
	promises: {
		readFile: async (path: string) => readFileSync(path),
		writeFile: async (path: string, contents: string) => writeFileSync(path, contents),
	},
};

const require_ = (name: string) => {
	if (name === 'fs' || name === 'node:fs') return fs;
	throw new Error(`Cannot find module '${name}' in the playground`);
};
const process_ = {
	// Report the exit now: the throw that stops the program may only reach the page as an
	// unhandled rejection, after the run has looked finished.
	exit: (code = 0) => {
		post({ kind: 'exit', code });
		throw new Exit(code);
	},
};
const Buffer_ = { byteLength: (s: string) => new TextEncoder().encode(String(s)).length };

function failed(e: unknown) {
	if (!(e instanceof Exit)) post({ kind: 'stderr', text: e instanceof Error ? `${e.name}: ${e.message}` : String(e) });
}

// The program's async part runs after it returns; a failure there arrives here.
self.addEventListener('unhandledrejection', (e) => {
	e.preventDefault();
	failed(e.reason);
});

self.onmessage = async (event: MessageEvent<string>) => {
	await init();
	const result = compile(event.data);
	if (result.diagnostics) post({ kind: result.ok ? 'warning' : 'error', text: result.diagnostics });
	if (!result.ok) return post({ kind: 'exit', code: 1 });
	try {
		new Function('require', 'process', 'Buffer', 'console', result.js)(
			require_,
			process_,
			Buffer_,
			console_,
		);
	} catch (e) {
		failed(e);
	}
	// The program's async part (file reads and writes) settles in microtasks, all of them
	// before a timer fires: then it has finished.
	setTimeout(() => post({ kind: 'exit', code: 0 }), 0);
};
