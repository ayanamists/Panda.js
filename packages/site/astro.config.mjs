import path from 'node:path';
import { fileURLToPath } from 'node:url';
import react from '@astrojs/react';
import sitemap from '@astrojs/sitemap';
import tailwindcss from '@tailwindcss/vite';
import { defineConfig } from 'astro/config';
import rehypeKatex from 'rehype-katex';
import rehypeRaw from 'rehype-raw';
import remarkDirective from 'remark-directive';
import remarkGfm from 'remark-gfm';
import remarkMath from 'remark-math';
import rehypeAdmonition from './src/lib/markdown/rehype-admonition.ts';
import rehypeCjk from './src/lib/markdown/rehype-cjk.ts';
import rehypeCodeFrame from './src/lib/markdown/rehype-code-frame.ts';
import rehypeHeadings from './src/lib/markdown/rehype-headings.ts';
import rehypePostCitation from './src/lib/markdown/rehype-post-citation.ts';
import rehypeProofBlock from './src/lib/markdown/rehype-proof-block.ts';
import remarkDirectives from './src/lib/markdown/remark-directives.ts';
import { manuscriptShikiTheme, shikiLangAliases } from './src/lib/markdown/shiki-theme.ts';

const siteRoot = path.dirname(fileURLToPath(import.meta.url));

export default defineConfig({
  site: process.env.SITE_URL || 'https://ayayaya.org',
  output: 'static',
  outDir: './out',
  trailingSlash: 'never',
  build: {
    format: 'file',
  },
  integrations: [
    react(),
    sitemap({
      filter: (page) => !page.includes('/proofs/lean-demo'),
    }),
  ],
  vite: {
    plugins: [tailwindcss()],
  },
  markdown: {
    gfm: true,
    shikiConfig: {
      theme: manuscriptShikiTheme,
      langAlias: shikiLangAliases,
      wrap: false,
    },
    remarkPlugins: [remarkGfm, remarkMath, remarkDirective, remarkDirectives],
    rehypePlugins: [
      rehypeRaw,
      [rehypePostCitation, { siteRoot }],
      [rehypeProofBlock, { siteRoot }],
      [rehypeKatex, { strict: false }],
      rehypeAdmonition,
      rehypeHeadings,
      rehypeCodeFrame,
      rehypeCjk,
    ],
  },
});
