# Duckstruct docs site

The Duckstruct documentation, built with [Astro](https://astro.build) and
[Starlight](https://starlight.astro.build).

```bash
npm install
npm run dev      # http://localhost:4321/duckstruct/
npm run build    # outputs to dist/
```

- Pages: `src/content/docs/` (Markdown/MDX; the sidebar is set in `astro.config.mjs`)
- Theme colours and fonts: `src/styles/theme.css`
- Duckstruct code highlighting: `../dscode/syntaxes/duckstruct.tmLanguage.json`, shared with the
  VS Code extension
- Benchmarks page: its table is read from `../bench/README.md` when the site is built
  (`src/components/benchmarks/results.ts`)
- Logo: `src/assets/logo.svg` (source of truth: `../brand/logo.svg`)

Pushes to `main` deploy this site to GitHub Pages via `.github/workflows/deploy.yml`.
