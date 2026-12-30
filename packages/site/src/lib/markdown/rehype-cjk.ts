import type { Element, ElementContent, Root, Text } from 'hast';
import { visit } from 'unist-util-visit';

/**
 * Match contiguous runs of CJK Unified Ideographs, Hiragana, Katakana,
 * CJK symbols/punctuation, and Fullwidth forms — preserving Panda's
 * Chinese 楷体 / English italic typography rule (`em .cjk { font-style: normal }`).
 */
const CJK_RUN_RE =
  /([\u3000-\u303F\u3040-\u309F\u30A0-\u30FF\u3400-\u4DBF\u4E00-\u9FFF\uF900-\uFAFF\uFF00-\uFFEF]+)/g;

const SKIP_TAGS = new Set(['pre', 'code', 'script', 'style', 'svg', 'math', 'kbd', 'samp']);

function hasSkipClass(node: Element): boolean {
  const cls: unknown = node.properties?.className;
  const list = Array.isArray(cls) ? cls.map(String) : typeof cls === 'string' ? cls.split(/\s+/) : [];
  return (
    list.includes('katex') ||
    list.includes('katex-display') ||
    list.includes('proof-block') ||
    list.includes('cjk')
  );
}

export default function rehypeCjk() {
  return (tree: Root) => {
    const walk = (node: Root | Element) => {
      if (node.type === 'element') {
        if (SKIP_TAGS.has(node.tagName) || hasSkipClass(node)) {
          return;
        }
      }

      const nextChildren: ElementContent[] = [];
      let changed = false;

      for (const child of node.children) {
        if (child.type === 'text' && CJK_RUN_RE.test(child.value)) {
          CJK_RUN_RE.lastIndex = 0;
          changed = true;
          const parts = child.value.split(CJK_RUN_RE);
          for (const part of parts) {
            if (!part) continue;
            if (CJK_RUN_RE.test(part)) {
              CJK_RUN_RE.lastIndex = 0;
              nextChildren.push({
                type: 'element',
                tagName: 'span',
                properties: { className: ['cjk'] },
                children: [{ type: 'text', value: part }],
              });
            } else {
              nextChildren.push({ type: 'text', value: part } as Text);
            }
          }
        } else {
          if (child.type === 'element') {
            walk(child);
          }
          nextChildren.push(child as ElementContent);
        }
      }

      if (changed) {
        node.children = nextChildren;
      }
    };

    // Ensure visit import is valid and walk root cleanly
    visit(tree, 'root', (root) => walk(root));
  };
}
