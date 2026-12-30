import assert from 'node:assert/strict';
import path from 'node:path';
import test from 'node:test';
import { fileURLToPath } from 'node:url';
import rehypeRaw from 'rehype-raw';
import rehypeStringify from 'rehype-stringify';
import remarkDirective from 'remark-directive';
import remarkGfm from 'remark-gfm';
import remarkParse from 'remark-parse';
import remarkRehype from 'remark-rehype';
import { unified } from 'unified';
import rehypeAdmonition from '../src/lib/markdown/rehype-admonition.js';
import rehypeCjk from '../src/lib/markdown/rehype-cjk.js';
import rehypeHeadings from '../src/lib/markdown/rehype-headings.js';
import rehypeProofBlock from '../src/lib/markdown/rehype-proof-block.js';
import remarkDirectives from '../src/lib/markdown/remark-directives.js';

const siteRoot = path.resolve(path.dirname(fileURLToPath(import.meta.url)), '..');

async function compileMarkdown(md: string): Promise<string> {
  const file = await unified()
    .use(remarkParse)
    .use(remarkGfm)
    .use(remarkDirective)
    .use(remarkDirectives)
    .use(remarkRehype, { allowDangerousHtml: true })
    .use(rehypeRaw)
    .use(rehypeProofBlock, { siteRoot })
    .use(rehypeAdmonition)
    .use(rehypeHeadings)
    .use(rehypeCjk)
    .use(rehypeStringify)
    .process(md);
  return String(file);
}

test('rehypeCjk wraps CJK text in <span class="cjk"> while leaving Latin and code untouched', async () => {
  const html = await compileMarkdown('这是 *楷体* 和 *italic* 以及 `中文代码`');
  assert.match(html, /<em><span class="cjk">楷体<\/span><\/em>/);
  assert.match(html, /<em>italic<\/em>/);
  assert.match(html, /<code>中文代码<\/code>/);
});

test('rehypeAdmonition upgrades legacy HTML divs and :::note directives', async () => {
  const html = await compileMarkdown(
    '<div class="admonition" data-admonition-type="warning">小心</div>\n\n:::note\n提示\n:::\n',
  );
  assert.match(html, /admonition-enhanced admonition-warning/);
  assert.match(html, /WARNING/);
  assert.match(html, /admonition-enhanced admonition-note/);
  assert.match(html, /NOTE/);
});

test('rehypeHeadings adds stable ids and § anchor links', async () => {
  const html = await compileMarkdown('## 形式系统');
  assert.match(html, /<h2 id="形式系统">/);
  assert.match(html, /class="heading-anchor"/);
  assert.match(html, />§<\/a>/);
});

test('::proof directive renders verified Lean 4 semantic HTML and embedded infoview payload', async () => {
  const html = await compileMarkdown('::proof{src="lean-nat-demo" chunk="add-comm" title="Comm"}');
  assert.match(html, /class="proof-block not-prose proof-prover-lean4 proof-has-states"/);
  assert.match(html, /Lean 4\.18\.0 ✓/);
  assert.match(html, /https:\/\/live\.lean-lang\.org\/#code=/);
  assert.match(html, /data-hover="Nat : Type/);
  assert.match(html, /<script type="application\/json" class="pf-data">/);
});
