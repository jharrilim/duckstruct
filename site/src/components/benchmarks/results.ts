// The benchmarks' results, read out of `bench/README.md` as the site is built. That's where they're kept
// (`bench/run.py` prints its table), so this page never says something else. Anything that isn't as expected
// there stops the build, rather than leave a gap in the page.
import readme from '../../../../bench/README.md?raw';

export interface Row {
	name: string;
	/** Whether Rust's version is the one that's written as Rust usually is, not step by step. */
	idiomatic: boolean;
	/** Milliseconds: Duckstruct, Rust, and Rust with overflow checks. */
	times: number[];
	/** Megabytes, at most: Duckstruct and Rust. */
	memory: number[];
}

const wrong = (what: string): never => {
	throw new Error(`bench/README.md: ${what} (site/src/components/benchmarks/results.ts reads it)`);
};

/** The rows of the table that starts with `header`, each cut into cells. */
function tableAfter(header: string): string[][] {
	const lines = readme.split('\n');
	const start = lines.findIndex((l) => l.startsWith(header));
	if (start === -1) wrong(`there's no table that starts with "${header}"`);
	const rows = lines.slice(start + 2);
	const end = rows.findIndex((l) => !l.startsWith('|'));
	return rows.slice(0, end === -1 ? undefined : end).map((l) =>
		l
			.split('|')
			.slice(1, -1)
			.map((cell) => cell.trim()),
	);
}

function amount(cell: string, unit: string): number {
	const found = cell.match(/^(\d+) (\w+)$/);
	if (!found || found[2] !== unit) wrong(`"${cell}" isn't a number of ${unit}`);
	return Number(found![1]);
}

/** What each benchmark mostly measures. */
export const about = new Map(
	tableAfter('| Benchmark | Mostly measures |').map(([name, what]) => [name.replaceAll('`', ''), what]),
);

export const rows: Row[] = [];
for (const cells of tableAfter('| Benchmark | Duckstruct | Rust | Rust, checked |')) {
	const idiomatic = cells[0].endsWith('vs idiomatic');
	const name = idiomatic ? rows.at(-1)?.name : cells[0];
	if (cells.length !== 8 || !name || !about.has(name)) wrong(`the row "${cells.join(' | ')}" isn't as expected`);
	rows.push({
		name: name!,
		idiomatic,
		times: cells.slice(1, 4).map((c) => amount(c, 'ms')),
		memory: cells.slice(6, 8).map((c) => amount(c, 'MB')),
	});
}

/** When, how and on what they were measured, as a sentence. */
export const measured =
	readme.match(/^Measured on [^.]*(?:\.\d[^.]*)*\./m)?.[0].replace(/\s+/g, ' ') ??
	wrong('it doesn\'t say "Measured on"');

/** Which of `values` are the least: none if they all are, as then nothing's won. */
export function winners(values: number[]): boolean[] {
	const least = Math.min(...values);
	const won = values.map((v) => v === least);
	return won.every(Boolean) ? won.map(() => false) : won;
}
