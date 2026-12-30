import type { Element, ElementContent, Properties, Root } from 'hast';
import { visit } from 'unist-util-visit';
import { loadProofChunk } from '../proofs/loader.js';
import { buildLean4WebUrl, type ProofArtifact, type ProofChunk, type ProofToken } from '../proofs/schema.js';

function getClassList(node: Element): string[] {
  const cls: unknown = node.properties?.className;
  if (Array.isArray(cls)) return cls.map(String);
  if (typeof cls === 'string') return cls.split(/\s+/).filter(Boolean);
  return [];
}

function splitTokensIntoLines(tokens: ProofToken[]): ProofToken[][] {
  const lines: ProofToken[][] = [[]];
  for (const tok of tokens) {
    const parts = tok.text.split('\n');
    for (let i = 0; i < parts.length; i++) {
      if (i > 0) lines.push([]);
      if (parts[i].length > 0) {
        lines[lines.length - 1].push({ ...tok, text: parts[i] });
      }
    }
  }
  return lines;
}

function renderTokenNode(tok: ProofToken): ElementContent {
  const classes = [`pf-tok`, `pf-tok-${tok.kind}`];
  if (tok.hover) classes.push('pf-has-hover');
  if (tok.stateId !== undefined) classes.push('pf-has-state');

  const props: Properties = {
    className: classes,
  };
  if (tok.defId) props.id = tok.defId;
  if (tok.hover) props['data-hover'] = tok.hover;
  if (tok.stateId !== undefined) {
    props['data-state-id'] = String(tok.stateId);
    props.tabIndex = 0;
    props.role = 'button';
  }

  if (tok.ref?.url) {
    return {
      type: 'element',
      tagName: 'a',
      properties: {
        ...props,
        href: tok.ref.url,
        target: '_blank',
        rel: ['noopener', 'noreferrer'],
      },
      children: [{ type: 'text', value: tok.text }],
    };
  }

  if (tok.ref?.id) {
    return {
      type: 'element',
      tagName: 'a',
      properties: {
        ...props,
        href: `#${tok.ref.id}`,
      },
      children: [{ type: 'text', value: tok.text }],
    };
  }

  return {
    type: 'element',
    tagName: 'span',
    properties: props,
    children: [{ type: 'text', value: tok.text }],
  };
}

export function buildProofBlockElement(
  artifact: ProofArtifact,
  chunk: ProofChunk,
  options: { src: string; chunkName: string; title?: string; mode?: string },
): Element {
  const lines = splitTokensIntoLines(chunk.tokens);
  const hasStates = chunk.states.length > 0;
  const playgroundUrl =
    artifact.prover === 'lean4'
      ? buildLean4WebUrl(chunk.playgroundCode || chunk.raw)
      : undefined;

  const lineElements: Element[] = lines.map((lineTokens, idx) => {
    const lineStateIds = [
      ...new Set(
        lineTokens
          .map((t) => t.stateId)
          .filter((id): id is number => id !== undefined),
      ),
    ];
    const primaryStateId = lineStateIds[lineStateIds.length - 1];

    return {
      type: 'element',
      tagName: 'span',
      properties: {
        className: [
          'pf-line',
          ...(primaryStateId !== undefined ? ['pf-line-interactive'] : []),
        ],
        'data-line': String(idx + 1),
        ...(primaryStateId !== undefined ? { 'data-state-id': String(primaryStateId) } : {}),
      },
      children: [
        {
          type: 'element',
          tagName: 'span',
          properties: { className: ['pf-line-no'], ariaHidden: 'true' },
          children: [{ type: 'text', value: String(idx + 1) }],
        },
        {
          type: 'element',
          tagName: 'span',
          properties: { className: ['pf-line-code'] },
          children:
            lineTokens.length > 0
              ? lineTokens.map(renderTokenNode)
              : [{ type: 'text', value: ' ' }],
        },
      ],
    };
  });

  const headerActions: ElementContent[] = [];

  if (hasStates) {
    headerActions.push({
      type: 'element',
      tagName: 'button',
      properties: {
        type: 'button',
        className: ['pf-btn', 'pf-btn-mode'],
        'data-proof-toggle-mode': 'true',
        ariaPressed: options.mode === 'inline' ? 'true' : 'false',
      },
      children: [
        {
          type: 'text',
          value: options.mode === 'inline' ? 'Interactive' : 'Show all goals',
        },
      ],
    });
  }

  if (playgroundUrl) {
    headerActions.push({
      type: 'element',
      tagName: 'a',
      properties: {
        href: playgroundUrl,
        target: '_blank',
        rel: ['noopener', 'noreferrer'],
        className: ['pf-btn', 'pf-btn-playground'],
      },
      children: [{ type: 'text', value: 'Lean4Web ↗' }],
    });
  }

  headerActions.push({
    type: 'element',
    tagName: 'button',
    properties: {
      type: 'button',
      className: ['pf-btn', 'pf-btn-copy'],
      'data-proof-copy': 'true',
      ariaLabel: 'Copy proof source',
    },
    children: [{ type: 'text', value: 'Copy' }],
  });

  const initialState = hasStates ? chunk.states[0] : undefined;
  const infoviewChildren: ElementContent[] = initialState
    ? [
        {
          type: 'element',
          tagName: 'div',
          properties: { className: ['pf-infoview-header'] },
          children: [
            {
              type: 'element',
              tagName: 'span',
              properties: { className: ['pf-infoview-label'] },
              children: [{ type: 'text', value: 'Proof State' }],
            },
            {
              type: 'element',
              tagName: 'span',
              properties: { className: ['pf-infoview-nav'] },
              children: [
                {
                  type: 'element',
                  tagName: 'button',
                  properties: {
                    type: 'button',
                    className: ['pf-step-btn'],
                    'data-proof-prev': 'true',
                    ariaLabel: 'Previous proof state',
                  },
                  children: [{ type: 'text', value: '‹' }],
                },
                {
                  type: 'element',
                  tagName: 'span',
                  properties: { className: ['pf-step-counter'], 'data-proof-counter': 'true' },
                  children: [{ type: 'text', value: `1 / ${chunk.states.length}` }],
                },
                {
                  type: 'element',
                  tagName: 'button',
                  properties: {
                    type: 'button',
                    className: ['pf-step-btn'],
                    'data-proof-next': 'true',
                    ariaLabel: 'Next proof state',
                  },
                  children: [{ type: 'text', value: '›' }],
                },
              ],
            },
          ],
        },
        {
          type: 'element',
          tagName: 'div',
          properties: { className: ['pf-infoview-body'], 'data-proof-infoview-body': 'true' },
          children: renderStateSummaryElements(initialState),
        },
      ]
    : [];

  // Safely escape JSON for embedding inside a <script type="application/json"> tag
  const safePayload = JSON.stringify({
    prover: artifact.prover,
    version: artifact.version,
    raw: chunk.raw,
    states: chunk.states,
  }).replace(/</g, '\\u003c');

  return {
    type: 'element',
    tagName: 'section',
    properties: {
      className: [
        'proof-block',
        'not-prose',
        `proof-prover-${artifact.prover}`,
        ...(hasStates ? ['proof-has-states'] : []),
      ],
      'data-proof-src': options.src,
      'data-proof-chunk': options.chunkName,
      'data-proof-prover': artifact.prover,
      'data-proof-mode': options.mode ?? 'interactive',
      ariaLabel: options.title || `${artifact.version} verified proof`,
    },
    children: [
      {
        type: 'element',
        tagName: 'div',
        properties: { className: ['pf-header'] },
        children: [
          {
            type: 'element',
            tagName: 'div',
            properties: { className: ['pf-meta'] },
            children: [
              {
                type: 'element',
                tagName: 'span',
                properties: {
                  className: ['pf-badge'],
                  title: `Verified by ${artifact.version} (${artifact.sourcePath})`,
                },
                children: [{ type: 'text', value: `${artifact.version} ✓` }],
              },
              ...(options.title
                ? [
                    {
                      type: 'element' as const,
                      tagName: 'span',
                      properties: { className: ['pf-title'] },
                      children: [{ type: 'text' as const, value: options.title }],
                    },
                  ]
                : []),
            ],
          },
          {
            type: 'element',
            tagName: 'div',
            properties: { className: ['pf-actions'] },
            children: headerActions,
          },
        ],
      },
      {
        type: 'element',
        tagName: 'div',
        properties: { className: ['pf-body'] },
        children: [
          {
            type: 'element',
            tagName: 'div',
            properties: { className: ['proof-code-pane'] },
            children: [
              {
                type: 'element',
                tagName: 'pre',
                properties: { className: ['proof-pre'] },
                children: [
                  {
                    type: 'element',
                    tagName: 'code',
                    properties: { className: ['proof-code'] },
                    children: lineElements,
                  },
                ],
              },
            ],
          },
          ...(hasStates
            ? [
                {
                  type: 'element' as const,
                  tagName: 'aside',
                  properties: {
                    className: ['pf-infoview'],
                    'data-proof-infoview': 'true',
                    ariaLabel: 'Interactive proof state',
                  },
                  children: infoviewChildren,
                },
              ]
            : []),
        ],
      },
      {
        type: 'element',
        tagName: 'div',
        properties: {
          className: ['pf-tooltip'],
          role: 'tooltip',
          hidden: true,
          'data-proof-tooltip': 'true',
        },
        children: [],
      },
      {
        type: 'element',
        tagName: 'script',
        properties: {
          type: 'application/json',
          className: ['pf-data'],
        },
        children: [{ type: 'text', value: safePayload }],
      },
    ],
  };
}

function renderStateSummaryElements(state: ProofChunk['states'][number]): ElementContent[] {
  const out: ElementContent[] = [];

  if (state.tactic) {
    out.push({
      type: 'element',
      tagName: 'div',
      properties: { className: ['pf-state-tactic'] },
      children: [
        ...(state.line
          ? [
              {
                type: 'element' as const,
                tagName: 'span',
                properties: { className: ['pf-state-line'] },
                children: [{ type: 'text' as const, value: `L${state.line}` }],
              },
            ]
          : []),
        {
          type: 'element',
          tagName: 'code',
          properties: {},
          children: [{ type: 'text', value: state.tactic }],
        },
      ],
    });
  }

  if (state.goals.length === 0 && state.messages.length === 0) {
    out.push({
      type: 'element',
      tagName: 'div',
      properties: { className: ['pf-goals-done'] },
      children: [{ type: 'text', value: 'Goals accomplished ✓' }],
    });
  }

  for (const goal of state.goals) {
    const goalChildren: ElementContent[] = [];
    if (goal.name) {
      goalChildren.push({
        type: 'element',
        tagName: 'div',
        properties: { className: ['pf-goal-case'] },
        children: [{ type: 'text', value: `case ${goal.name}` }],
      });
    }
    for (const hyp of goal.hypotheses) {
      goalChildren.push({
        type: 'element',
        tagName: 'div',
        properties: { className: ['pf-hyp'] },
        children: [
          {
            type: 'element',
            tagName: 'span',
            properties: { className: ['pf-hyp-name'] },
            children: [{ type: 'text', value: hyp.names.join(' ') }],
          },
          { type: 'text', value: ' : ' },
          {
            type: 'element',
            tagName: 'span',
            properties: { className: ['pf-hyp-type'] },
            children: [{ type: 'text', value: hyp.type }],
          },
          ...(hyp.value
            ? [
                { type: 'text' as const, value: ' := ' },
                {
                  type: 'element' as const,
                  tagName: 'span',
                  properties: { className: ['pf-hyp-val'] },
                  children: [{ type: 'text' as const, value: hyp.value }],
                },
              ]
            : []),
        ],
      });
    }
    goalChildren.push({
      type: 'element',
      tagName: 'div',
      properties: { className: ['pf-goal-turnstile'] },
      children: [
        {
          type: 'element',
          tagName: 'span',
          properties: { className: ['pf-turnstile'] },
          children: [{ type: 'text', value: goal.goalPrefix ?? '⊢ ' }],
        },
        {
          type: 'element',
          tagName: 'span',
          properties: { className: ['pf-goal-conclusion'] },
          children: [{ type: 'text', value: goal.conclusion }],
        },
      ],
    });
    out.push({
      type: 'element',
      tagName: 'div',
      properties: { className: ['pf-goal'] },
      children: goalChildren,
    });
  }

  for (const msg of state.messages) {
    out.push({
      type: 'element',
      tagName: 'div',
      properties: { className: ['pf-msg', `pf-msg-${msg.severity}`] },
      children: [{ type: 'text', value: msg.text }],
    });
  }

  return out;
}

export interface RehypeProofBlockOptions {
  siteRoot?: string;
}

export default function rehypeProofBlock(options: RehypeProofBlockOptions = {}) {
  return (tree: Root) => {
    visit(tree, 'element', (node: Element, index, parent) => {
      if (!parent || typeof index !== 'number') return;
      if (node.tagName !== 'div') return;
      const classes = getClassList(node);
      if (!classes.includes('proof-block-placeholder')) return;

      const src = String(node.properties?.['data-proof-src'] ?? node.properties?.dataProofSrc ?? '');
      const chunkName = String(
        node.properties?.['data-proof-chunk'] ?? node.properties?.dataProofChunk ?? 'full',
      );
      const title = String(
        node.properties?.['data-proof-title'] ?? node.properties?.dataProofTitle ?? '',
      );
      const mode = String(
        node.properties?.['data-proof-mode'] ?? node.properties?.dataProofMode ?? 'interactive',
      );

      if (!src) {
        throw new Error('proof block is missing required `src` attribute');
      }

      const loaded = loadProofChunk(src, chunkName, options.siteRoot);
      parent.children[index] = buildProofBlockElement(loaded.artifact, loaded.chunk, {
        src,
        chunkName: loaded.chunkName,
        title: title || undefined,
        mode,
      });
    });
  };
}
