// The programs in the playground's Samples menu, in the menu's order; the first is the one
// the editor starts with. Each is a file in samples/, so it can be checked with
// `ds compile samples/<name>.ds` and `node samples/<name>.js`.
import duckTyping from './samples/duck-typing.ds?raw';
import hello from './samples/hello.ds?raw';
import fibonacci from './samples/fibonacci.ds?raw';
import structsAndTraits from './samples/structs-and-traits.ds?raw';
import enumsAndMatch from './samples/enums-and-match.ds?raw';
import loopsAndFolds from './samples/loops-and-folds.ds?raw';
import arraySearch from './samples/array-search.ds?raw';
import resultsAndOptions from './samples/results-and-options.ds?raw';
import guards from './samples/guards.ds?raw';

export interface Sample {
	name: string;
	code: string;
}

export const samples: Sample[] = [
	{ name: 'Duck typing', code: duckTyping },
	{ name: 'Hello, world', code: hello },
	{ name: 'Fibonacci', code: fibonacci },
	{ name: 'Structs and traits', code: structsAndTraits },
	{ name: 'Enums and match', code: enumsAndMatch },
	{ name: 'Loops, folds and break', code: loopsAndFolds },
	{ name: 'Searching arrays', code: arraySearch },
	{ name: 'Result, Option and ?', code: resultsAndOptions },
	{ name: 'Guards', code: guards },
];
