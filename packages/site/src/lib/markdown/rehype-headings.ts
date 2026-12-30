import type { Element, Root } from 'hast';
import { toString } from 'hast-util-to-string';
import { visit } from 'unist-util-visit';

const HEADING_TAGS = new Set(['h2', 'h3', 'h4', 'h5', 'h6']);

function slugifyHeading(text: string): string {
  return text
    .trim()
    .toLowerCase()
    .replace(/[^\p{L}\p{N}\s-]/gu, '')
    .replace(/\s+/g, '-')
    .replace(/-+/g, '-')
    .replace(/^-|-$/g, '');
}

/**
 * Ensures every article heading (h2-h6) has a stable id and prepends
 * the signature `§` anchor link matching the Manuscript design.
 */
export default function rehypeHeadings() {
  return (tree: Root) => {
    const seen = new Map<string, number>();

    visit(tree, 'element', (node: Element) => {
      if (!HEADING_TAGS.has(node.tagName)) return;

      let id = typeof node.properties?.id === 'string' ? node.properties.id : '';
      if (!id) {
        const base = slugifyHeading(toString(node)) || 'section';
        const count = seen.get(base) ?? 0;
        seen.set(base, count + 1);
        id = count === 0 ? base : `${base}-${count}`;
        node.properties = { ...node.properties, id };
      }

      const alreadyAnchored = node.children.some(
        (child) =>
          child.type === 'element' &&
          child.tagName === 'a' &&
          Array.isArray(child.properties?.className) &&
          child.properties.className.includes('heading-anchor'),
      );
      if (alreadyAnchored) return;

      node.children.unshift({
        type: 'element',
        tagName: 'a',
        properties: {
          href: `#${id}`,
          className: ['heading-anchor'],
          ariaLabel: `Link to ${toString(node)}`,
        },
        children: [{ type: 'text', value: '§' }],
      });
    });
  };
}
