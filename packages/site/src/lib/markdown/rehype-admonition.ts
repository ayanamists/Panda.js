import type { Element, ElementContent, Root } from 'hast';
import { visit } from 'unist-util-visit';

function getClassList(node: Element): string[] {
  const cls: unknown = node.properties?.className;
  if (Array.isArray(cls)) return cls.map(String);
  if (typeof cls === 'string') return cls.split(/\s+/).filter(Boolean);
  return [];
}

function makeIconSvg(kind: string): Element {
  const paths: ElementContent[] =
    kind === 'WARNING'
      ? [
          {
            type: 'element',
            tagName: 'path',
            properties: {
              d: 'M10.29 3.86 1.82 18a2 2 0 0 0 1.71 3h16.94a2 2 0 0 0 1.71-3L13.71 3.86a2 2 0 0 0-3.42 0Z',
            },
            children: [],
          },
          {
            type: 'element',
            tagName: 'line',
            properties: { x1: '12', y1: '9', x2: '12', y2: '13' },
            children: [],
          },
          {
            type: 'element',
            tagName: 'line',
            properties: { x1: '12', y1: '17', x2: '12.01', y2: '17' },
            children: [],
          },
        ]
      : kind === 'NOTE'
        ? [
            {
              type: 'element',
              tagName: 'circle',
              properties: { cx: '12', cy: '12', r: '10' },
              children: [],
            },
            {
              type: 'element',
              tagName: 'line',
              properties: { x1: '12', y1: '16', x2: '12', y2: '12' },
              children: [],
            },
            {
              type: 'element',
              tagName: 'line',
              properties: { x1: '12', y1: '8', x2: '12.01', y2: '8' },
              children: [],
            },
          ]
        : [
            {
              type: 'element',
              tagName: 'rect',
              properties: { x: '3', y: '3', width: '18', height: '18', rx: '2' },
              children: [],
            },
            {
              type: 'element',
              tagName: 'circle',
              properties: { cx: '8', cy: '12', r: '1' },
              children: [],
            },
            {
              type: 'element',
              tagName: 'circle',
              properties: { cx: '12', cy: '12', r: '1' },
              children: [],
            },
            {
              type: 'element',
              tagName: 'circle',
              properties: { cx: '16', cy: '12', r: '1' },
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
      strokeWidth: '1.75',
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
