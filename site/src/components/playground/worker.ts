/// <reference lib="webworker" />
// One run of the playground: compile the source with the wasm compiler, then run the
// JavaScript it gives. The page starts a new worker for every run and ends it when the
// next run starts or the run takes too long, so a program that never ends, or a compiler
// panic, takes nothing else down.
//
// Compiled programs are written for Node: `print` is `console.log`, the `file` module
// calls `require("fs")`, and a failed `?` at the top level calls `process.exit(1)`. Each
// gets a stand-in here: output goes back to the page, and files live in memory for the run.
// The `net` module isn't one of them: a page can't open sockets, so a program that uses it
// stops with a message saying so.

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

// Files written during the run, as bytes; reading anything else fails as Node would. A
// read gives bytes, as Node's `readFile` with no encoding gives a `Buffer`: the `file`
// module checks and decodes the text itself.
const files = new Map<string, Uint8Array>();
const notFound = (path: string) =>
	Object.assign(new Error(`ENOENT: no such file or directory, open '${path}'`), { code: 'ENOENT' });
const readFileSync = (path: string) => {
	const data = files.get(String(path));
	if (data === undefined) throw notFound(path);
	return new Uint8Array(data);
};
const writeFileSync = (path: string, contents: Uint8Array | string) => {
	const data =
		typeof contents === 'string' ? new TextEncoder().encode(contents) : new Uint8Array(contents);
	files.set(String(path), data);
};
const fs = {
	readFileSync,
	writeFileSync,
	promises: {
		readFile: async (path: string) => readFileSync(path),
		writeFile: async (path: string, contents: Uint8Array | string) => writeFileSync(path, contents),
	},
};

const NETWORK = new Set(['net', 'dns', 'dgram', 'node:net', 'node:dns', 'node:dgram']);
const require_ = (name: string) => {
	if (name === 'fs' || name === 'node:fs') return fs;
	if (NETWORK.has(name)) {
		post({
			kind: 'stderr',
			text: "the playground can't run programs that use `net`: a page can't open sockets. Compile it with `ds` and run it with Node, or build it with LLVM.",
		});
		return process_.exit(1);
	}
	throw new Error(`Cannot find module '${name}' in the playground`);
};
const process_ = {
	// A page has no environment: the `os` module's `env` finds every variable unset.
	env: {} as Record<string, string>,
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
