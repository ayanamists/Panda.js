import type { Element, ElementContent, Root } from 'hast';
import { visit } from 'unist-util-visit';
import { rhodoneaPath, superellipsePath } from '../geometry/bohemian-math.ts';

function getClassList(node: Element): string[] {
  const cls: unknown = node.properties?.className;
  if (Array.isArray(cls)) return cls.map(String);
  if (typeof cls === 'string') return cls.split(/\s+/).filter(Boolean);
  return [];
}

function makeIconSvg(kind: string): Element {
  /* Computed mathematical emblems: Astroid superellipse (WARNING) & 4-petal Rhodonea (NOTE) */
  const paths: ElementContent[] =
    kind === 'WARNING'
      ? [
          {
            type: 'element',
            tagName: 'path',
            properties: {
              d: superellipsePath(12, 12, 9.5, 9.5, 0.82, 64),
            },
            children: [],
          },
          {
            type: 'element',
            tagName: 'line',
            properties: { x1: '12', y1: '7.8', x2: '12', y2: '13' },
            children: [],
          },
          {
            type: 'element',
            tagName: 'circle',
            properties: { cx: '12', cy: '15.8', r: '0.85', fill: 'currentColor', stroke: 'none' },
            children: [],
          },
        ]
      : kind === 'NOTE'
        ? [
            {
              type: 'element',
              tagName: 'path',
              properties: {
                d: rhodoneaPath(12, 12, 9.5, 2, 0, 72),
              },
              children: [],
            },
            {
              type: 'element',
              tagName: 'circle',
              properties: { cx: '12', cy: '12', r: '1.6', fill: 'currentColor', stroke: 'none' },
              children: [],
            },
          ]
        : [
            {
              type: 'element',
              tagName: 'path',
              properties: { d: superellipsePath(12, 12, 9, 9, 0.85, 64) },
              children: [],
            },
            {
              type: 'element',
              tagName: 'circle',
              properties: { cx: '12', cy: '12', r: '2' },
              children: [],
            },
          ];

  return {
    type: 'element',
    tagName: 'svg',
    properties: {
      xmlns: 'http://www.w3.org/2000/svg',
      viewBox: '0 0 24 24',
      fill: 'none',
      stroke: 'currentColor',
      strokeWidth: '1.4',
      strokeLinecap: 'round',
      strokeLinejoin: 'round',
      ariaHidden: 'true',
      className: ['admonition-icon'],
    },
    children: paths,
  };
}

/**
 * Enhances `<div class="admonition" data-admonition-type="note|warning">`
 * (and `:::note` / `:::warning` remark directives) into styled callout cards
 * with inline SVG icons and zero client JS.
 */
export default function rehypeAdmonition() {
  return (tree: Root) => {
    visit(tree, 'element', (node: Element) => {
      if (node.tagName !== 'div') return;
      const classes = getClassList(node);
      if (!classes.includes('admonition') || classes.includes('admonition-enhanced')) return;

      const rawType = String(
        node.properties?.dataAdmonitionType ??
          node.properties?.['data-admonition-type'] ??
          'note',
      );
      const upper = rawType.toUpperCase();

      const originalChildren = node.children;
      node.properties = {
        ...node.properties,
        className: ['admonition', 'admonition-enhanced', `admonition-${rawType.toLowerCase()}`],
        'data-admonition-type': rawType.toLowerCase(),
      };

      node.children = [
        {
          type: 'element',
          tagName: 'div',
          properties: { className: ['admonition-title'] },
          children: [
            makeIconSvg(upper),
            {
              type: 'element',
              tagName: 'span',
              properties: {},
              children: [{ type: 'text', value: upper }],
            },
          ],
        },
        {
          type: 'element',
          tagName: 'div',
          properties: { className: ['admonition-content'] },
          children: originalChildren,
        },
      ];
    });
  };
}
