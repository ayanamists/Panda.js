import { expect, test, type Page } from '@playwright/test';

async function opacity(locator: ReturnType<Page['locator']>) {
  return locator.evaluate((el) => getComputedStyle(el).opacity);
}

test('GET / is an HTTP 302 redirect to /zh-cn', async ({ page, request }) => {
  const response = await request.get('/', { maxRedirects: 0 });
  expect(response.status()).toBe(302);
  expect(response.headers()['location']).toBe('/zh-cn');

  await page.goto('/');
  await expect(page).toHaveURL(/\/zh-cn\/?$/);
  await expect(page.getByLabel('李晨曦')).toBeVisible();
});

test('homepage name is visible on first paint (no fade-from-zero LCP)', async ({ page }) => {
  await page.goto('/zh-cn', { waitUntil: 'domcontentloaded' });
  const name = page.getByLabel('李晨曦');
  await expect(name).toBeVisible();
  expect(await opacity(page.locator('h1'))).toBe('1');
});

test('archive lists posts and opens an article', async ({ page }) => {
  await page.goto('/zh-cn/posts');
  await expect(page.getByRole('heading', { name: 'Archive' })).toBeVisible();

  await page.getByRole('link', { name: /十分钟搞懂 Hindley-Milner/ }).click();
  await expect(page).toHaveURL(/\/zh-cn\/posts\/hindley-milner\/?$/);
  await expect(page.locator('h1')).toContainText('Hindley-Milner');
});

test('article body is in the first document and not opacity 0', async ({ page }) => {
  const pageErrors: string[] = [];
  page.on('pageerror', (error) => pageErrors.push(error.message));

  await page.goto('/zh-cn/posts/hindley-milner', { waitUntil: 'domcontentloaded' });
  await expect(page.locator('h1')).toContainText('十分钟搞懂 Hindley-Milner 类型系统');
  await expect(page.locator('article')).toBeVisible();
  await expect(page.locator('article')).toContainText('类型推理');
  expect(await opacity(page.locator('article'))).toBe('1');

  const fadedAncestor = await page.locator('article').evaluate((el) => {
    for (let node: Element | null = el; node; node = node.parentElement) {
      if (getComputedStyle(node).opacity === '0') return node.tagName;
    }
    return null;
  });
  expect(fadedAncestor).toBeNull();
  expect(pageErrors, pageErrors.join('\n')).toEqual([]);
});

test('language switcher reaches the Japanese article', async ({ page }) => {
  await page.goto('/zh-cn/posts/hindley-milner');
  await page.getByLabel('Select Language', { exact: true }).click();
  await page.getByRole('menuitem', { name: /日本語/ }).click();
  await expect(page).toHaveURL(/\/ja\/posts\/hindley-milner\/?$/);
  await expect(page.locator('h1')).toContainText('Hindley-Milner');
  await expect(page.locator('article')).toBeVisible();
});

test('garden sits on the same row as 主页 and 博客', async ({ page }) => {
  await page.goto('/zh-cn');
  const home = await page.getByRole('link', { name: '主页' }).boundingBox();
  const blog = await page.getByRole('link', { name: '博客' }).boundingBox();
  const garden = await page.getByRole('button', { name: '园地' }).boundingBox();
  expect(home && blog && garden).toBeTruthy();
  const mid = (box: { y: number; height: number }) => box.y + box.height / 2;
  expect(Math.abs(mid(home!) - mid(garden!))).toBeLessThan(2);
  expect(Math.abs(mid(blog!) - mid(garden!))).toBeLessThan(2);
});

test('garden menu is centered on 园地 and dismisses', async ({ page }) => {
  await page.goto('/zh-cn');
  const trigger = page.getByRole('button', { name: '园地' });
  await trigger.click();
  const menu = page.getByRole('menu');
  await expect(menu.getByRole('menuitem', { name: '格言' })).toBeVisible();

  const triggerBox = await trigger.boundingBox();
  const menuBox = await menu.boundingBox();
  expect(triggerBox).toBeTruthy();
  expect(menuBox).toBeTruthy();
  const triggerCenter = triggerBox!.x + triggerBox!.width / 2;
  const menuCenter = menuBox!.x + menuBox!.width / 2;
  expect(Math.abs(triggerCenter - menuCenter), 'menu should sit under 园地').toBeLessThan(4);
  expect(menuBox!.y).toBeGreaterThan(triggerBox!.y + triggerBox!.height);
  expect(menuBox!.y - (triggerBox!.y + triggerBox!.height)).toBeLessThan(16);

  await page.locator('main').click({ position: { x: 20, y: 20 } });
  await expect(menu).toHaveCount(0);
});

test('garden menu opens mottos', async ({ page }) => {
  await page.goto('/zh-cn');
  await page.getByRole('button', { name: '园地' }).click();
  await page.getByRole('menuitem', { name: '格言' }).click();
  await expect(page).toHaveURL(/\/zh-cn\/favorites\/mottos\/?$/);
  await expect(page.locator('h1')).toContainText('格言');
  await expect(page.getByText(/Edsger W\.\s*Dijkstra/)).toBeVisible();
});

test('Lean 4 literate proof block supports tactic stepping, hover tooltip, inline goals, and Lean4Web', async ({
  page,
}) => {
  const pageErrors: string[] = [];
  page.on('pageerror', (err) => pageErrors.push(err.message));

  await page.goto('/zh-cn/proofs/lean-demo');
  const addComm = page.locator('.proof-block[data-proof-chunk="add-comm"]');
  await expect(addComm).toBeVisible();
  await expect(addComm.locator('.pf-badge')).toContainText('Lean 4.18.0 ✓');

  // Step through tactic proof states via Infoview Next button
  await expect(addComm.locator('[data-proof-counter]')).toHaveText('1 / 3');
  await expect(addComm.locator('[data-proof-infoview-body]')).toContainText('n + m = m + n');

  await addComm.locator('[data-proof-next]').click();
  await expect(addComm.locator('[data-proof-counter]')).toHaveText('2 / 3');
  await expect(addComm.locator('[data-proof-infoview-body]')).toContainText('case zero');

  await addComm.locator('[data-proof-next]').click();
  await expect(addComm.locator('[data-proof-counter]')).toHaveText('3 / 3');
  await expect(addComm.locator('[data-proof-infoview-body]')).toContainText('case succ');
  await expect(addComm.locator('[data-proof-infoview-body]')).toContainText('ih');

  // Hover shows type/doc tooltip
  await addComm.locator('[data-hover]').first().hover();
  await expect(addComm.locator('[data-proof-tooltip]')).toBeVisible();

  // Toggle inline "Show all goals" mode
  await addComm.locator('[data-proof-toggle-mode]').click();
  await expect(addComm.locator('.pf-inline-state')).toHaveCount(3);

  // Lean4Web playground link is present
  const href = await addComm.locator('.pf-btn-playground').getAttribute('href');
  expect(href).toMatch(/^https:\/\/live\.lean-lang\.org\/#code=/);

  expect(pageErrors, pageErrors.join('\n')).toEqual([]);
});

test('homepage separates Publications and Blog with direct post links and interactive Pensées', async ({ page }) => {
  await page.goto('/zh-cn');
  await expect(page.getByRole('heading', { name: '学术论文' })).toBeVisible();
  await expect(page.getByRole('heading', { name: '博客' })).toBeVisible();
  await expect(page.getByText('Two Approaches to Fast Bytecode Frontend for Static Analysis')).toBeVisible();

  // Clicking Pensées cycles aphorism counter
  const pensee = page.locator('[data-pensee-box]');
  await expect(pensee.locator('[data-pensee-idx]')).toHaveText('1 / 4 ↻');
  await pensee.click();
  await expect(pensee.locator('[data-pensee-idx]')).toHaveText('2 / 4 ↻');

  // Clicking the first Blog entry navigates directly to the post (no collapse accordion)
  await page.getByRole('link', { name: /从 Hugo 到 Next\.js/ }).click();
  await expect(page).toHaveURL(/\/zh-cn\/posts\/migrate\/?$/);
});

test('archive filters categories without reload', async ({ page }) => {
  await page.goto('/zh-cn/posts');
  const countEl = page.locator('[data-archive-count]');
  const initialCount = await countEl.textContent();

  const catButtons = page.locator('[data-cat-btn]');
  const totalBtns = await catButtons.count();
  if (totalBtns > 1) {
    await catButtons.nth(1).click();
    await expect(catButtons.nth(1)).toHaveAttribute('aria-pressed', 'true');
    const filteredCount = await countEl.textContent();
    expect(filteredCount).not.toBe(initialCount);

    await catButtons.first().click();
    await expect(countEl).toHaveText(initialCount!);
  }
});

test('article promotes footnotes to right-margin sidenotes and loads transparent frieze', async ({ page }) => {
  await page.setViewportSize({ width: 1400, height: 900 });
  await page.goto('/zh-cn/posts/lambda-the-origin');

  // Transparent Bohemian frieze headpiece loads cleanly
  const lightFrieze = page.locator('.bohemian-frieze-headpiece .frieze-light');
  await expect(lightFrieze).toBeVisible();
  const natWidth = await lightFrieze.evaluate((img: HTMLImageElement) => img.naturalWidth);
  expect(natWidth).toBeGreaterThan(200);

  // Footnotes promoted to marginalia sidenotes without vertical overlap
  const cards = page.locator('#sidenotes-rail .sidenote-card');
  const count = await cards.count();
  expect(count).toBeGreaterThan(0);

  const rects = await cards.evaluateAll((els) =>
    els.map((e) => {
      const r = e.getBoundingClientRect();
      return { top: r.top, bottom: r.bottom };
    }),
  );
  for (let i = 1; i < rects.length; i++) {
    expect(rects[i].top).toBeGreaterThanOrEqual(rects[i - 1].bottom - 1);
  }
});

test('dark mode switches background and keeps article prose readable (light text on dark bg)', async ({
  page,
}) => {
  await page.emulateMedia({ colorScheme: 'light' });
  await page.goto('/zh-cn/posts/hindley-milner');

  // Starts in light mode
  expect(await page.evaluate(() => document.documentElement.classList.contains('dark'))).toBe(false);
  const lightParaColor = await page.locator('article p').first().evaluate((el) => getComputedStyle(el).color);

  // Toggle dark mode
  await page.getByLabel('Theme Switch').click();
  await expect.poll(() => page.evaluate(() => document.documentElement.classList.contains('dark'))).toBe(true);

  const darkBodyBg = await page.evaluate(() => getComputedStyle(document.body).backgroundColor);
  const darkSheetBg = await page
    .locator('.folio-sheet')
    .first()
    .evaluate((el) => getComputedStyle(el).backgroundColor);
  const darkParaColor = await page.locator('article p').first().evaluate((el) => getComputedStyle(el).color);
  const darkHeadingColor = await page.locator('article h2').first().evaluate((el) => getComputedStyle(el).color);
  const darkCodeBg = await page.locator('.code-frame').first().evaluate((el) => getComputedStyle(el).backgroundColor);

  // Bohemian Folio dark palette: obsidian-plum velvet outer + salon sheet + warm parchment ink
  expect(darkBodyBg).toBe('rgb(12, 8, 16)');
  expect(darkSheetBg).toBe('rgb(23, 16, 28)');
  expect(darkCodeBg).toBe('rgb(30, 21, 37)');
  expect(darkParaColor).not.toBe(lightParaColor);
  expect(darkParaColor).toBe('rgb(239, 229, 213)');
  expect(darkHeadingColor).toBe('rgb(250, 233, 196)');

  // Persists across reload and navigation to Lean demo
  await page.reload();
  expect(await page.evaluate(() => document.documentElement.classList.contains('dark'))).toBe(true);
  await page.goto('/zh-cn/proofs/lean-demo');
  expect(await page.evaluate(() => document.documentElement.classList.contains('dark'))).toBe(true);
  const darkProofBg = await page.locator('.proof-block').first().evaluate((el) => getComputedStyle(el).backgroundColor);
  expect(darkProofBg).toBe('rgb(30, 21, 37)');
});
