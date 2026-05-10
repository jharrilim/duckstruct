/**
 * Duckstruct syntax for Prism (see https://prismjs.com/extending).
 * Loaded on the server (SSG) via docusaurus.config.ts and on the client via clientModules.
 */
import { Prism } from 'prism-react-renderer';
import type { Grammar } from 'prismjs';

const duckstructGrammar: Grammar = {
  comment: /\/\/.*/,
  string: {
    pattern: /"(?:[^"\\]|\\.)*"/,
    greedy: true,
  },
  keyword:
    /\b(?:f|let|if|else|for|in|where|while|use|as|pub|mod|new|struct|trait|impl|root)\b/,
  boolean: /\b(?:true|false)\b/,
  number: /\b\d+\b/,
  operator: /::|==|!=|<=|>=|&&|\|\||[+*/%-=<>!&|]+/,
  punctuation: /[{}[\]().,;:]|\|/,
  property: {
    pattern: /(\.)[a-zA-Z_]\w*/,
    lookbehind: true,
  },
  'class-name': /\b[A-Z][a-zA-Z0-9_]*\b/,
  identifier: /\b[a-zA-Z_][a-zA-Z0-9_]*\b/,
};

Prism.languages.duckstruct = duckstructGrammar;
