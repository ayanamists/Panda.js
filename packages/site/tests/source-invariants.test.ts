import assert from 'node:assert/strict';
import fs from 'node:fs';
import path from 'node:path';
import test from 'node:test';
import { fileURLToPath } from 'node:url';

const root = path.resolve(path.dirname(fileURLToPath(import.meta.url)), '..');
const srcRoot = path.join(root, 'src');

function walk(dir: string): string[] {
  const out: string[] = [];
  for (const ent of fs.readdirSync(dir, { withFileTypes: true })) {
    const p = path.join(dir, ent.name);
    if (ent.isDirectory()) out.push(...walk(p));
    else if (/\.(astro|tsx|ts|jsx|js|mjs|css)$/.test(ent.name)) out.push(p);
  }
  return out;
}

test('source does not pull HeroUI or framer-motion onto the critical path', () => {
  const hits = walk(srcRoot).flatMap((file) => {
    const text = fs.readFileSync(file, 'utf8');
    return /from\s+['"](?:@heroui\/|framer-motion)/.test(text)
      ? [path.relative(root, file)]
      : [];
  });
  assert.deepEqual(hits, []);
});

test('homepage LCP name is not faded in from opacity 0', () => {
  const page = fs.readFileSync(path.join(srcRoot, 'pages/[locale]/index.astro'), 'utf8');
  assert.match(page, /<h1>/);
  assert.doesNotMatch(page, /<h1[^>]*animate-fade/);
});

test('draft posts are filtered out of static generation', () => {
  const page = fs.readFileSync(path.join(srcRoot, 'pages/[locale]/posts/[slug].astro'), 'utf8');
  assert.match(page, /!p\.entry\.data\.draft/);
});

test('static hosting has a real root redirect in public/_redirects', () => {
  const redirects = fs.readFileSync(path.join(root, 'public/_redirects'), 'utf8');
  assert.match(redirects, /^\/\s+\/zh-cn\s+30[12]\s*$/m);
});
