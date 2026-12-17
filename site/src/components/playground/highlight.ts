// Highlights Duckstruct for the playground's editor, with the grammar and themes the docs'
// code blocks use (astro.config.mjs), so code looks the same in both. Shiki's JavaScript
// regex engine is small; the grammar needs nothing it lacks.
import { createHighlighterCore, type HighlighterCore } from '@shikijs/core';
import { createJavaScriptRegexEngine } from '@shikijs/engine-javascript';
import dark from '@shikijs/themes/github-dark-default';
import light from '@shikijs/themes/github-light-default';
import grammar from '../../../../dscode/syntaxes/duckstruct.tmLanguage.json';

let highlighter: Promise<HighlighterCore> | undefined;

function load() {
	highlighter ??= createHighlighterCore({
		engine: createJavaScriptRegexEngine(),
		// The JSON's types are wider than Shiki's grammar type, but it is one.
		langs: [grammar as never],
		themes: [dark, light],
	});
	return highlighter;
}

/**
 * Fills `into` with `code` as coloured spans: the dark theme's colour, and the light
 * theme's in `--shiki-light` (used under `:root[data-theme='light']`).
 */
export async function highlight(code: string, into: HTMLElement) {
	const h = await load();
	const lines = h.codeToTokens(code, {
		lang: grammar.name,
		themes: { dark: 'github-dark-default', light: 'github-light-default' },
		defaultColor: 'dark',
	}).tokens;
	const nodes: Node[] = [];
	lines.forEach((line, i) => {
		if (i > 0) nodes.push(document.createTextNode('\n'));
		for (const token of line) {
			const span = document.createElement('span');
			span.textContent = token.content;
			for (const [property, value] of Object.entries(token.htmlStyle ?? {})) {
				span.style.setProperty(property, value);
			}
			nodes.push(span);
		}
	});
	// A final newline needs something after it to take up its line.
	if (code.endsWith('\n')) nodes.push(document.createTextNode(' '));
	into.replaceChildren(...nodes);
}
