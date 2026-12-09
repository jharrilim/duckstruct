// @ts-check
import { readFileSync } from 'node:fs';
import { defineConfig } from 'astro/config';
import starlight from '@astrojs/starlight';

const duckstructGrammar = JSON.parse(
	readFileSync(new URL('./src/grammars/duckstruct.tmLanguage.json', import.meta.url), 'utf8'),
);

// https://astro.build/config
export default defineConfig({
	site: 'https://josephharrisonlim.com',
	base: '/duckstruct',
	integrations: [
		starlight({
			title: 'Duckstruct',
			description: 'Strongly-typed duck typing, inferred at compile time.',
			logo: { src: './src/assets/logo.svg' },
			social: [{ icon: 'github', label: 'GitHub', href: 'https://github.com/jharrilim/duckstruct' }],
			components: { ThemeSelect: './src/components/ThemeToggle.astro' },
			editLink:{ baseUrl: 'https://github.com/jharrilim/duckstruct/edit/main/site/' },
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
			sidebar: [
				{ label: 'Start here', items: ['intro', 'quickstart'] },
				{
					label: 'Language',
					items: ['syntax-basics', 'core-types', 'functions-and-traits', 'modules-and-imports'],
				},
				{ label: 'Tooling', items: ['cli'] },
			],
		}),
	],
});
