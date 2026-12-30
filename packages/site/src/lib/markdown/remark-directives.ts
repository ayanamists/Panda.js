import type { Code, Root } from 'mdast';
import { visit } from 'unist-util-visit';

interface DirectiveNode {
  type: 'containerDirective' | 'leafDirective' | 'textDirective';
  name: string;
  attributes?: Record<string, string | null | undefined>;
  data?: Record<string, unknown>;
  children?: unknown[];
}

function parseMetaAttrs(meta: string): Record<string, string> {
  const attrs: Record<string, string> = {};
  const re = /([A-Za-z0-9_-]+)\s*=\s*(?:"([^"]*)"|'([^']*)'|([^\s}]+))/g;
  let match: RegExpExecArray | null;
  while ((match = re.exec(meta)) !== null) {
    attrs[match[1]] = match[2] ?? match[3] ?? match[4] ?? '';
  }
  return attrs;
}

/**
 * Supports:
 * - `:::note` / `:::warning` container directives -> `<div class="admonition" data-admonition-type="...">`
 * - `::proof{src="lean-nat-demo" chunk="add-comm"}` or `:::proof{...}:::` -> `<div class="proof-block-placeholder" ...>`
 * - Fenced ```` ```proof src="lean-nat-demo" chunk="add-comm" ```` -> `<div class="proof-block-placeholder" ...>`
 */
export default function remarkDirectives() {
  return (tree: Root) => {
    visit(tree, (node: unknown, index, parent) => {
      const n = node as DirectiveNode | Code;

      if (n.type === 'containerDirective' || n.type === 'leafDirective') {
        const name = n.name.toLowerCase();
        if (name === 'note' || name === 'warning' || name === 'tip' || name === 'info') {
          const data = (n.data ??= {});
          data.hName = 'div';
          data.hProperties = {
            className: ['admonition'],
            'data-admonition-type': name,
          };
          return;
        }

        if (name === 'proof') {
          const src = n.attributes?.src ?? '';
          const chunk = n.attributes?.chunk ?? 'full';
          const title = n.attributes?.title ?? '';
          const mode = n.attributes?.mode ?? 'interactive';
          const data = (n.data ??= {});
          data.hName = 'div';
          data.hProperties = {
            className: ['proof-block-placeholder'],
            'data-proof-src': src,
            'data-proof-chunk': chunk,
            ...(title ? { 'data-proof-title': title } : {}),
            'data-proof-mode': mode,
          };
          n.children = [];
          return;
        }
      }

      if (n.type === 'code' && n.lang === 'proof' && parent && typeof index === 'number') {
        const attrs = parseMetaAttrs(n.meta ?? '');
        const fallbackBody = n.value.trim();
        const src = attrs.src || parseMetaAttrs(fallbackBody).src || '';
        const chunk = attrs.chunk || parseMetaAttrs(fallbackBody).chunk || 'full';
        const title = attrs.title || parseMetaAttrs(fallbackBody).title || '';
        const mode = attrs.mode || parseMetaAttrs(fallbackBody).mode || 'interactive';

        (parent as { children: unknown[] }).children[index] = {
          type: 'paragraph',
          data: {
            hName: 'div',
            hProperties: {
              className: ['proof-block-placeholder'],
              'data-proof-src': src,
              'data-proof-chunk': chunk,
              ...(title ? { 'data-proof-title': title } : {}),
              'data-proof-mode': mode,
            },
          },
          children: [],
        };
      }
    });
  };
}
