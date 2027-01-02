import { getCollection, type CollectionEntry } from 'astro:content';
import { isLocale, type Locale } from './i18n.js';

export interface ParsedPost {
  slug: string;
  locale: Locale;
  entry: CollectionEntry<'posts'>;
}

/**
 * Parse collection entry ID (`hindley-milner.zh-cn` or `hindley-milner.zh-cn.md`)
 * into `{ slug, locale }`. Skips non-locale drafts like `*.draft`.
 */
export function parsePostId(id: string): { slug: string; locale: Locale } | null {
  const base = id.replace(/\.md$/i, '');
  const lastDot = base.lastIndexOf('.');
  if (lastDot <= 0) return null;
  const slug = base.slice(0, lastDot);
  const locale = base.slice(lastDot + 1);
  if (!isLocale(locale)) return null;
  return { slug, locale };
}

export async function getAllParsedPosts(): Promise<ParsedPost[]> {
  const entries = await getCollection('posts');
  const out: ParsedPost[] = [];
  for (const entry of entries) {
    const parsed = parsePostId(entry.id);
    if (!parsed) continue;
    out.push({ slug: parsed.slug, locale: parsed.locale, entry });
  }
  return out;
}

export async function getPublishedPostsByLocale(locale: Locale): Promise<ParsedPost[]> {
  const all = await getAllParsedPosts();
  return all
    .filter((p) => p.locale === locale && !p.entry.data.draft)
    .sort((a, b) => b.entry.data.date.getTime() - a.entry.data.date.getTime());
}

export async function getPostLocales(slug: string): Promise<Locale[]> {
  const all = await getAllParsedPosts();
  return all
    .filter((p) => p.slug === slug && !p.entry.data.draft)
    .map((p) => p.locale);
}

/** Return neighboring newer/older posts in the same locale for folio pagination. */
export async function getAdjacentPosts(
  locale: Locale,
  slug: string,
): Promise<{ newer: ParsedPost | null; older: ParsedPost | null }> {
  const list = await getPublishedPostsByLocale(locale);
  const idx = list.findIndex((p) => p.slug === slug);
  if (idx === -1) return { newer: null, older: null };
  return {
    newer: idx > 0 ? list[idx - 1] : null,
    older: idx < list.length - 1 ? list[idx + 1] : null,
  };
}

/** Polish raw ASCII double-hyphens in essay titles into proper em-dashes. */
export function formatEditorialTitle(title: string): string {
  return title.replace(/\s--\s/g, ' — ');
}

export type JewelTone = 'teal' | 'gold' | 'ruby' | 'plum';

const CATEGORY_TONES: Record<string, JewelTone> = {
  学术: 'ruby',
  Academics: 'ruby',
  学術: 'ruby',
  编程语言: 'ruby',
  PL: 'ruby',
  'Programming Languages': 'ruby',
  プログラミング言語: 'ruby',
  算法: 'gold',
  Algorithms: 'gold',
  アルゴリズム: 'gold',
  编程实践: 'gold',
  'Programming Practice': 'gold',
  プログラミング実践: 'gold',
  网络: 'teal',
  Network: 'teal',
  Systems: 'teal',
  计算机历史: 'plum',
  History: 'plum',
  コンピューターの歴史: 'plum',
};

const TONE_CYCLE: readonly JewelTone[] = ['teal', 'gold', 'plum', 'ruby'];

/** Deterministically map a category label to one of the four Bohemian jewel enamel tones. */
export function getCategoryTone(category: string): JewelTone {
  const mapped = CATEGORY_TONES[category];
  if (mapped) return mapped;
  let hash = 0;
  for (let i = 0; i < category.length; i++) {
    hash = (hash * 31 + category.charCodeAt(i)) >>> 0;
  }
  return TONE_CYCLE[hash % TONE_CYCLE.length];
}

/** Extract a clean plain-text excerpt from raw markdown body for previews. */
export function extractExcerpt(body: string | undefined, maxLen = 115): string {
  if (!body) return '';
  const cleaned = body
    .replace(/<div[^>]*class="admonition"[\s\S]*?<\/div>/gi, '')
    .replace(/```[\s\S]*?```/g, '')
    .replace(/\$\$[\s\S]*?\$\$/g, '')
    .replace(/!\[[^\]]*\]\([^)]*\)/g, '')
    .replace(/\[([^\]]+)\]\([^)]*\)/g, '$1')
    .replace(/\[\^[^\]]+\]/g, '')
    .replace(/\[@[^\]]+\]/g, '')
    .replace(/^#+\s.*$/gm, '')
    .replace(/^>\s?/gm, '')
    .replace(/[*_`~]/g, '')
    .replace(/\$[^$\n]+\$/g, (m) => m.slice(1, -1))
    .replace(/^\s*[-*+]\s+/gm, '')
    .replace(/\s+/g, ' ')
    .trim();
  if (cleaned.length <= maxLen) return cleaned;
  return `${cleaned.slice(0, maxLen).trimEnd()}…`;
}
