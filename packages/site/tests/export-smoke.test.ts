import assert from 'node:assert/strict';
import fs from 'node:fs';
import http from 'node:http';
import path from 'node:path';
import test from 'node:test';
import { fileURLToPath } from 'node:url';

const root = path.resolve(path.dirname(fileURLToPath(import.meta.url)), '..');
const outDir = path.join(root, 'out');

function requireOut() {
  if (!fs.existsSync(outDir)) {
    throw new Error('out/ is missing. Run yarn build before yarn test:export');
  }
}

function readOut(rel: string) {
  requireOut();
  const direct = path.join(outDir, rel);
  const withIndex = path.join(outDir, rel, 'index.html');
  if (fs.existsSync(direct) && fs.statSync(direct).isFile()) return fs.readFileSync(direct, 'utf8');
  if (fs.existsSync(withIndex)) return fs.readFileSync(withIndex, 'utf8');
  throw new Error(`missing export: ${rel}`);
}

test('exported / is a no-JS static redirect to /zh-cn', () => {
  const html = readOut('index.html');
  assert.match(html, /http-equiv="refresh"[^>]*url=\/zh-cn/i);
  assert.match(html, /href="\/zh-cn"/);
});

test('Cloudflare _redirects is copied into the export', () => {
  requireOut();
  const text = fs.readFileSync(path.join(outDir, '_redirects'), 'utf8');
  assert.match(text, /^\/\s+\/zh-cn\s+30[12]\s*$/m);
});

test('homepage HTML paints the calligraphy name directly without frieze banner', () => {
  const html = readOut('zh-cn.html');
  assert.match(html, /aria-label="李晨曦"/);
  assert.doesNotMatch(html, /<h1[^>]*animate-fade/);
  assert.doesNotMatch(html, /frieze-light\.webp/);
});

test('article HTML has content, CJK spans, KaTeX, transparent friezes, and tiny asset footprint', () => {
  const html = readOut('zh-cn/posts/hindley-milner.html');
  assert.match(html, /<article[\s>]/);
  assert.match(html, /Hindley-Milner/);
  assert.match(html, /class="cjk"/);
  assert.match(html, /class="katex"/);
  assert.match(html, /\/imgs\/ornaments\/frieze-light\.webp/);
  assert.match(html, /\/imgs\/ornaments\/frieze-dark\.webp/);
  assert.equal(fs.existsSync(path.join(outDir, 'imgs/ornaments/frieze-light.webp')), true);
  assert.equal(fs.existsSync(path.join(outDir, 'imgs/ornaments/frieze-dark.webp')), true);

  const urls = [...html.matchAll(/(?:src|href)="(\/_astro\/[^"]+\.(?:js|css))"/g)].map((m) => m[1]);
  const unique = [...new Set(urls)];
  let bytes = 0;
  for (const url of unique) {
    const file = path.join(outDir, decodeURIComponent(url).replace(/^\//, ''));
    assert.equal(fs.existsSync(file), true, `missing ${url}`);
    bytes += fs.statSync(file).size;
  }
  const kb = bytes / 1024;
  assert.ok(kb < 200, `Astro first-load JS+CSS is ${kb.toFixed(1)} KB; expected < 200 KB`);
});

test('citations and converted migrate.zh-cn.md render cleanly', () => {
  const church = readOut('zh-cn/posts/lambda-the-origin.html');
  assert.match(church, /Church/i);
  assert.match(church, /csl-bib-body|csl-entry/);

  const migrate = readOut('zh-cn/posts/migrate.html');
  assert.match(migrate, /从 Hugo 到 Next\.js/);
  assert.match(migrate, /<em><span class="cjk">楷体字<\/span><\/em>/);
});

test('Lean 4 literate demo page exports static tokens and Infoview data', () => {
  const html = readOut('zh-cn/proofs/lean-demo.html');
  assert.match(html, /Lean 4\.18\.0 ✓/);
  assert.match(html, /my_add_comm/);
  assert.match(html, /live\.lean-lang\.org\/#code=/);
  assert.match(html, /class="pf-infoview"/);
});

test('static file server serves / as a redirect document', async () => {
  requireOut();
  const server = http.createServer((req, res) => {
    const urlPath = req.url === '/' ? '/index.html' : (req.url ?? '/index.html');
    const file = path.join(outDir, decodeURIComponent(urlPath));
    if (!file.startsWith(outDir) || !fs.existsSync(file) || fs.statSync(file).isDirectory()) {
      res.writeHead(404);
      res.end();
      return;
    }
    res.writeHead(200, { 'content-type': file.endsWith('.html') ? 'text/html' : 'text/plain' });
    res.end(fs.readFileSync(file));
  });
  await new Promise<void>((resolve) => server.listen(0, '127.0.0.1', resolve));
  const { port } = server.address() as { port: number };
  try {
    const rootRes = await fetch(`http://127.0.0.1:${port}/`);
    const rootHtml = await rootRes.text();
    assert.equal(rootRes.status, 200);
    assert.match(rootHtml, /url=\/zh-cn/i);

    const home = await fetch(`http://127.0.0.1:${port}/zh-cn.html`);
    const homeHtml = await home.text();
    assert.equal(home.status, 200);
    assert.match(homeHtml, /aria-label="李晨曦"/);
  } finally {
    await new Promise<void>((resolve, reject) =>
      server.close((err) => (err ? reject(err) : resolve())),
    );
  }
});
