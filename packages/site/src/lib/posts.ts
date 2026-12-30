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
