import type { Element, Root } from 'hast';
import { visit } from 'unist-util-visit';

function getClassList(node: Element): string[] {
  const cls: unknown = node.properties?.className;
  if (Array.isArray(cls)) return cls.map(String);
  if (typeof cls === 'string') return cls.split(/\s+/).filter(Boolean);
  return [];
}

/**
 * Wraps Shiki-highlighted `<pre class="astro-code">` blocks in a styled frame
 * with a lightweight copy button (`data-copy-code`). Skips proof blocks.
 */
export default function rehypeCodeFrame() {
  return (tree: Root) => {
    visit(tree, 'element', (node: Element, index, parent) => {
      if (!parent || typeof index !== 'number') return;
      if (node.tagName !== 'pre') return;

      const parentClasses = parent.type === 'element' ? getClassList(parent) : [];
      if (
        parentClasses.includes('code-frame') ||
        parentClasses.includes('proof-code-pane') ||
        parentClasses.includes('proof-block')
      ) {
        return;
      }

      const classes = getClassList(node);
      if (classes.includes('proof-pre')) return;

      const lang = String(node.properties?.dataLanguage ?? node.properties?.['data-language'] ?? '');

      const wrapper: Element = {
        type: 'element',
        tagName: 'div',
        properties: {
          className: ['code-frame', 'not-prose'],
          ...(lang ? { 'data-language': lang } : {}),
        },
        children: [
          {
            type: 'element',
            tagName: 'button',
            properties: {
              type: 'button',
              className: ['code-copy-btn'],
              'data-copy-code': 'true',
              ariaLabel: 'Copy code',
              title: 'Copy code',
            },
            children: [
              {
                type: 'element',
                tagName: 'span',
                properties: { className: ['code-copy-label'] },
                children: [{ type: 'text', value: 'Copy' }],
              },
            ],
          },
          node,
        ],
      };

      parent.children[index] = wrapper;
    });
  };
}
