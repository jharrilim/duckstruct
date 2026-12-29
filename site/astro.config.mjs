// @ts-check
import { readFileSync } from 'node:fs';
import { defineConfig } from 'astro/config';
import starlight from '@astrojs/starlight';

// The VS Code extension's grammar, so code looks the same in the docs and the editor.
const duckstructGrammar = JSON.parse(
	readFileSync(new URL('../dscode/syntaxes/duckstruct.tmLanguage.json', import.meta.url), 'utf8'),
);

const site = 'https://josephharrisonlim.com';
const base = '/duckstruct';

// Link-preview image (rendered from brand/og-image.html by brand/render-og.sh).
const ogImage = `${site}${base}/og.png`;
const ogImageAlt = 'The Duckstruct duck logo next to the tagline "A functional language that feels dynamic and compiles to native code."';

// https://astro.build/config
export default defineConfig({
	site,
	base,
	// The playground imports the grammar, and the benchmarks page their results, from outside this folder.
	vite: { server: { fs: { allow: ['.', '../dscode/syntaxes', '../bench'] } } },
	// Pages that moved under /guide and /docs: the old URLs still lead to them.
	redirects: {
		'/intro': `${base}/guide/intro/`,
		'/quickstart': `${base}/guide/quickstart/`,
		'/syntax-basics': `${base}/docs/syntax/`,
		...Object.fromEntries(
			['core-types', 'functions-and-traits', 'type-annotations', 'modules-and-imports', 'async', 'errors', 'cli'].map(
				(page) => [`/${page}`, `${base}/docs/${page}/`],
			),
		),
	},
	integrations: [
		starlight({
			title: 'Duckstruct',
			description: 'A functional language that feels dynamic and compiles to native code, with ahead-of-time partial evaluation.',
			logo: { src: './src/assets/logo.svg' },
			social: [{ icon: 'github', label: 'GitHub', href: 'https://github.com/jharrilim/duckstruct' }],
			components: {
				Header: './src/components/Header.astro',
				SiteTitle: './src/components/SiteTitle.astro',
				ThemeSelect: './src/components/ThemeToggle.astro',
			},
			head: [
				{ tag: 'meta', attrs: { property: 'og:image', content: ogImage } },
				{ tag: 'meta', attrs: { property: 'og:image:width', content: '1200' } },
				{ tag: 'meta', attrs: { property: 'og:image:height', content: '630' } },
				{ tag: 'meta', attrs: { property: 'og:image:alt', content: ogImageAlt } },
				{ tag: 'meta', attrs: { name: 'twitter:image', content: ogImage } },
				{ tag: 'meta', attrs: { name: 'twitter:image:alt', content: ogImageAlt } },
			],
			editLink: { baseUrl: 'https://github.com/jharrilim/duckstruct/edit/main/site/' },
			customCss: [
				'@fontsource-variable/space-grotesk',
				'@fontsource-variable/jetbrains-mono',
				'./src/styles/theme.css',
			],
			expressiveCode: {
				themes: ['github-dark-default', 'github-light-default'],
				shiki: { langs: [duckstructGrammar] },
				styleOverrides: {
					borderRadius: '0.6rem',
					codeFontFamily: "'JetBrains Mono Variable', ui-monospace, monospace",
					codeBackground: ({ theme }) => (theme.type === 'dark' ? '#0F1424' : '#F7F2E6'),
				},
			},
			routeMiddleware: './src/routeData.ts',
			sidebar: [
				{ label: 'Start here', items: ['guide/intro', 'guide/quickstart', 'guide/json-api'] },
				{
					label: 'Language',
					items: [
						'docs/syntax',
						'docs/core-types',
						'docs/functions-and-traits',
						'docs/type-annotations',
						'docs/modules-and-imports',
						'docs/async',
						'docs/errors',
						'docs/testing',
						'docs/benchmarking',
						'docs/calling-javascript',
						'docs/calling-c',
					],
				},
				{
					label: 'Core Concepts',
					items: [
						'docs/concepts/how-programs-are-compiled',
						'docs/concepts/type-inference',
						'docs/concepts/duck-constraints',
						'docs/concepts/compile-time-evaluation',
						'docs/concepts/unions-and-narrowing',
						'docs/concepts/immutability',
						'docs/concepts/memory-management',
						'docs/concepts/compared-to-other-languages',
					],
				},
				{
					label: 'Guides',
					items: [
						'guide/array-pipelines',
						'guide/running-programs',
						'guide/graceful-shutdown',
						'guide/tcp-server',
						'guide/http-middleware',
						'guide/http-login-cookie',
						'guide/http-streaming',
						'guide/websocket-client',
					],
				},
				{
					label: 'Reference',
					items: [
						'docs/reference/prelude',
						'docs/reference/strings',
						'docs/reference/bytes',
						'docs/reference/arrays',
						'docs/reference/unicode',
						'docs/reference/base32',
						'docs/reference/base64',
						'docs/reference/bench',
						'docs/reference/big',
						'docs/reference/bigfloat',
						'docs/reference/brotli',
						'docs/reference/browser',
						'docs/reference/browser-apis',
						'docs/reference/complex',
						'docs/reference/compress',
						'docs/reference/crypto',
						'docs/reference/csv',
						'docs/reference/dataframe',
						'docs/reference/decimal',
						'docs/reference/maps',
						'docs/reference/sets',
						'docs/reference/file',
						'docs/reference/flags',
						'docs/reference/hex',
						'docs/reference/hid',
						'docs/reference/html',
						'docs/reference/json',
						'docs/reference/log',
						'docs/reference/math',
						'docs/reference/mime',
						'docs/reference/random',
						'docs/reference/rational',
						'docs/reference/stats',
						'docs/reference/rows',
						'docs/reference/simd',
						'docs/reference/tensor',
						'docs/reference/plot',
						'docs/reference/gfx',
						'docs/reference/image',
						'docs/reference/font',
						'docs/reference/woff',
						'docs/reference/window',
						'docs/reference/audio',
						'docs/reference/ui',
						'docs/reference/regex',
						'docs/reference/task',
						'docs/reference/term',
						'docs/reference/thread',
						'docs/reference/time',
						'docs/reference/toml',
						'docs/reference/url',
						'docs/reference/usb',
						'docs/reference/path',
						'docs/reference/net',
						'docs/reference/http',
						'docs/reference/websocket',
						'docs/reference/yaml',
						'docs/reference/xml',
						'docs/reference/os',
						'docs/reference/sqlite',
					],
				},
				{ label: 'Tooling', items: ['docs/cli', 'docs/workspaces'] },
				// Newest first, after the index.
				{ label: 'Blog', items: ['blog', 'blog/comparing-duckstruct-binaries-with-rust'] },
			],
		}),
	],
});
