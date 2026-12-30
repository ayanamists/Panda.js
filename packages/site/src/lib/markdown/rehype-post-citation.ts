import path from 'node:path';
import type { Root } from 'hast';
import rehypeCitation from 'rehype-citation';

interface AstroVFile {
  path?: string;
  data?: {
    astro?: {
      frontmatter?: Record<string, unknown>;
    };
  };
}

function normalizeRelativeBibPath(raw: string, siteRoot: string): string {
  const migrated = raw.replace(/^src\/contents\/_bibs\//, 'src/content/bibs/');
  return path.isAbsolute(migrated) ? path.relative(siteRoot, migrated) : migrated;
}

/**
 * Runs `rehype-citation` only on posts that declare `bibliography` in their
 * frontmatter, resolving both new (`src/content/bibs/`) and legacy paths.
 */
export default function rehypePostCitation(options: { siteRoot?: string } = {}) {
  const siteRoot = options.siteRoot ?? process.cwd();

  return async (tree: Root, file: AstroVFile) => {
    const fm = file.data?.astro?.frontmatter;
    const bib = typeof fm?.bibliography === 'string' ? fm.bibliography : undefined;
    if (!bib) return;

    const csl = typeof fm?.['citation-style'] === 'string' ? fm['citation-style'] : undefined;
    const relBib = normalizeRelativeBibPath(bib, siteRoot);
    const relCsl = csl ? normalizeRelativeBibPath(csl, siteRoot) : undefined;

    const transformer = (rehypeCitation as unknown as (opts: Record<string, unknown>) => (tree: Root, file: unknown) => Promise<void>)({
      path: siteRoot,
      bibliography: relBib,
      ...(relCsl ? { csl: relCsl } : {}),
      linkCitations: true,
      suppressBibliography: false,
    });

    await transformer(tree, file);
  };
}
