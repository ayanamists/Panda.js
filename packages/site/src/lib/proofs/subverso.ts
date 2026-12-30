import crypto from 'node:crypto';
import type {
  ProofArtifact,
  ProofChunk,
  ProofGoal,
  ProofHypothesis,
  ProofMessage,
  ProofState,
  ProofToken,
  ProofTokenKind,
} from './schema.js';

/**
 * Minimal typed representation of SubVerso's `Highlighted` JSON output
 * produced by `lake exe subverso-extract-mod`.
 *
 * Reference: https://github.com/leanprover/subverso
 * `SubVerso.Highlighting.Highlighted` encodes Lean 4 modules as trees of
 * tokens, tactic proof-state spans, diagnostic spans, and raw text.
 */
export interface SubVersoToken {
  kind:
    | 'keyword'
    | 'const'
    | 'anonCtor'
    | 'var'
    | 'str'
    | 'docComment'
    | 'sort'
    | 'levelVar'
    | 'levelOp'
    | 'option'
    | 'unknown'
    | 'withType'
    | Record<string, unknown>;
  content: string;
}

export interface SubVersoHypothesis {
  names: string[];
  type: SubVersoHighlighted | string;
  val?: SubVersoHighlighted | string | null;
}

export interface SubVersoGoal {
  name?: string | null;
  goalPrefix?: string;
  hypotheses: SubVersoHypothesis[];
  conclusion: SubVersoHighlighted | string;
}

export interface SubVersoSpanInfo {
  severity: 'info' | 'warning' | 'error';
  message: string;
}

export type SubVersoHighlighted =
  | { token: SubVersoToken }
  | { text: string }
  | { seq: SubVersoHighlighted[] }
  | { tactics: { info: SubVersoGoal[]; startPos?: number; endPos?: number; content: SubVersoHighlighted } }
  | { span: { info: SubVersoSpanInfo[]; content: SubVersoHighlighted } }
  | { point: { kind: 'info' | 'warning' | 'error'; info: string } }
  | { unparsed: string };

export interface SubVersoModuleItem {
  defines?: string[];
  kind?: string;
  range?: { start: { line: number; column: number }; stop: { line: number; column: number } };
  code: SubVersoHighlighted;
}

export type SubVersoExtractOutput =
  | SubVersoHighlighted
  | SubVersoModuleItem[]
  | { items?: SubVersoModuleItem[]; code?: SubVersoHighlighted };

export interface ConvertSubVersoOptions {
  version: string;
  sourcePath: string;
  sourceText: string;
}

/** Flatten any SubVerso Highlighted tree to plain text (for goal types & raw text). */
export function highlightedToPlainText(node: SubVersoHighlighted | string | null | undefined): string {
  if (!node) return '';
  if (typeof node === 'string') return node;
  if ('text' in node) return node.text;
  if ('unparsed' in node) return node.unparsed;
  if ('token' in node) return node.token.content;
  if ('seq' in node) return node.seq.map(highlightedToPlainText).join('');
  if ('tactics' in node) return highlightedToPlainText(node.tactics.content);
  if ('span' in node) return highlightedToPlainText(node.span.content);
  if ('point' in node) return '';
  return '';
}

function classifySubVersoToken(tok: SubVersoToken): {
  kind: ProofTokenKind;
  hover?: string;
  defId?: string;
} {
  const k = tok.kind;
  if (typeof k === 'string') {
    switch (k) {
      case 'keyword':
        return { kind: 'keyword' };
      case 'const':
        return { kind: 'func' };
      case 'anonCtor':
        return { kind: 'ctor' };
      case 'var':
        return { kind: 'bound' };
      case 'str':
        return { kind: 'string' };
      case 'docComment':
        return { kind: 'comment' };
      case 'sort':
        return { kind: 'sort' };
      case 'levelVar':
      case 'levelOp':
        return { kind: 'type' };
      default:
        return { kind: 'plain' };
    }
  }

  // Object-tagged variants from Lean's JSON encoder (e.g. { const: { name, signature, docs } })
  if ('keyword' in k) {
    const info = k.keyword as { docs?: string; name?: string } | null;
    return { kind: 'keyword', hover: info?.docs ?? undefined };
  }
  if ('const' in k) {
    const info = k.const as { name?: string; signature?: string; docs?: string; isDef?: boolean };
    const hoverParts = [info.signature, info.docs].filter(Boolean);
    const isTypeLike =
      typeof info.signature === 'string' &&
      /\b(Type|Prop|Sort)\b/.test(info.signature.split('→').at(-1) ?? '');
    return {
      kind: isTypeLike ? 'type' : 'func',
      hover: hoverParts.length ? hoverParts.join('\n\n') : undefined,
      defId: info.isDef && info.name ? `def-${info.name}` : undefined,
    };
  }
  if ('anonCtor' in k) {
    const info = k.anonCtor as { signature?: string; docs?: string };
    return {
      kind: 'ctor',
      hover: [info.signature, info.docs].filter(Boolean).join('\n\n') || undefined,
    };
  }
  if ('var' in k) {
    const info = k.var as { type?: string };
    return { kind: 'bound', hover: info.type };
  }
  if ('withType' in k) {
    const info = k.withType as { type?: string };
    return { kind: 'func', hover: info.type };
  }
  if ('sort' in k) {
    const info = k.sort as { doc?: string } | null;
    return { kind: 'sort', hover: info?.doc ?? undefined };
  }
  if ('option' in k) {
    const info = k.option as { doc?: string } | null;
    return { kind: 'keyword', hover: info?.doc ?? undefined };
  }
  if ('str' in k) return { kind: 'string' };
  if ('docComment' in k) return { kind: 'comment' };
  return { kind: 'plain' };
}

function convertGoal(g: SubVersoGoal): ProofGoal {
  const hypotheses: ProofHypothesis[] = (g.hypotheses ?? []).map((h) => ({
    names: h.names ?? [],
    type: highlightedToPlainText(h.type).trim(),
    ...(h.val ? { value: highlightedToPlainText(h.val).trim() } : {}),
  }));
  return {
    ...(g.name ? { name: g.name } : {}),
    ...(g.goalPrefix ? { goalPrefix: g.goalPrefix } : {}),
    hypotheses,
    conclusion: highlightedToPlainText(g.conclusion).trim(),
  };
}

interface FlattenContext {
  tokens: ProofToken[];
  states: ProofState[];
}

function flattenHighlighted(
  node: SubVersoHighlighted,
  ctx: FlattenContext,
  inheritedStateId?: number,
  inheritedMessages: ProofMessage[] = [],
): void {
  if ('text' in node) {
    if (node.text.length > 0) {
      ctx.tokens.push({
        text: node.text,
        kind: node.text.trimStart().startsWith('--') ? 'comment' : 'plain',
        ...(inheritedStateId !== undefined ? { stateId: inheritedStateId } : {}),
      });
    }
    return;
  }

  if ('unparsed' in node) {
    if (node.unparsed.length > 0) {
      ctx.tokens.push({
        text: node.unparsed,
        kind: 'plain',
        ...(inheritedStateId !== undefined ? { stateId: inheritedStateId } : {}),
      });
    }
    return;
  }

  if ('token' in node) {
    const meta = classifySubVersoToken(node.token);
    ctx.tokens.push({
      text: node.token.content,
      kind: meta.kind,
      ...(meta.hover ? { hover: meta.hover } : {}),
      ...(meta.defId ? { defId: meta.defId } : {}),
      ...(inheritedStateId !== undefined ? { stateId: inheritedStateId } : {}),
    });
    return;
  }

  if ('seq' in node) {
    for (const child of node.seq) {
      flattenHighlighted(child, ctx, inheritedStateId, inheritedMessages);
    }
    return;
  }

  if ('tactics' in node) {
    const tacticText = highlightedToPlainText(node.tactics.content).trim();
    const stateId = ctx.states.length;
    ctx.states.push({
      tactic: tacticText || undefined,
      goals: (node.tactics.info ?? []).map(convertGoal),
      messages: [...inheritedMessages],
    });
    flattenHighlighted(node.tactics.content, ctx, stateId, []);
    return;
  }

  if ('span' in node) {
    const msgs: ProofMessage[] = (node.span.info ?? []).map((m) => ({
      severity: m.severity,
      text: m.message,
    }));
    const stateId = ctx.states.length;
    ctx.states.push({
      tactic: highlightedToPlainText(node.span.content).trim() || undefined,
      goals: [],
      messages: msgs,
    });
    flattenHighlighted(node.span.content, ctx, stateId, msgs);
    return;
  }

  if ('point' in node) {
    const msg: ProofMessage = { severity: node.point.kind, text: node.point.info };
    if (inheritedStateId !== undefined && ctx.states[inheritedStateId]) {
      ctx.states[inheritedStateId].messages.push(msg);
    } else {
      const stateId = ctx.states.length;
      ctx.states.push({ goals: [], messages: [msg] });
      ctx.tokens.push({ text: '', kind: 'plain', stateId });
    }
  }
}

function normalizeRoot(input: SubVersoExtractOutput): SubVersoHighlighted {
  if (Array.isArray(input)) {
    const seq: SubVersoHighlighted[] = [];
    for (const item of input) {
      seq.push(item.code);
      const txt = highlightedToPlainText(item.code);
      if (!txt.endsWith('\n')) {
        seq.push({ text: '\n' });
      }
    }
    return { seq };
  }
  if ('items' in input && Array.isArray(input.items)) {
    return normalizeRoot(input.items);
  }
  if ('code' in input && input.code) {
    return input.code;
  }
  return input as SubVersoHighlighted;
}

/**
 * Split a flat token stream into line-based records so we can slice cleanly by
 * `-- @chunk: <name>` ... `-- @end` comment markers while remapping stateIds.
 */
function splitTokensByLine(tokens: ProofToken[]): ProofToken[][] {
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

function buildChunkFromLines(
  lineTokens: ProofToken[][],
  allStates: ProofState[],
  playgroundCode?: string,
): ProofChunk {
  // Trim leading/trailing blank lines
  let start = 0;
  let end = lineTokens.length - 1;
  while (start <= end && lineTokens[start].every((t) => !t.text.trim())) start++;
  while (end >= start && lineTokens[end].every((t) => !t.text.trim())) end--;
  const slice = start <= end ? lineTokens.slice(start, end + 1) : [];

  const stateRemap = new Map<number, number>();
  const states: ProofState[] = [];
  const tokens: ProofToken[] = [];

  for (let lineIdx = 0; lineIdx < slice.length; lineIdx++) {
    if (lineIdx > 0) {
      tokens.push({ text: '\n', kind: 'plain' });
    }
    for (const tok of slice[lineIdx]) {
      let nextStateId: number | undefined;
      if (tok.stateId !== undefined && allStates[tok.stateId]) {
        if (!stateRemap.has(tok.stateId)) {
          const mapped = states.length;
          stateRemap.set(tok.stateId, mapped);
          states.push({
            ...allStates[tok.stateId],
            line: lineIdx + 1,
          });
        }
        nextStateId = stateRemap.get(tok.stateId);
      }
      tokens.push({
        ...tok,
        ...(nextStateId !== undefined ? { stateId: nextStateId } : { stateId: undefined }),
      });
    }
  }

  // Clean undefined keys for tidy JSON output
  const cleanTokens: ProofToken[] = tokens.map((t) => {
    const out: ProofToken = { text: t.text, kind: t.kind };
    if (t.defId) out.defId = t.defId;
    if (t.ref) out.ref = t.ref;
    if (t.hover) out.hover = t.hover;
    if (t.stateId !== undefined) out.stateId = t.stateId;
    return out;
  });

  const raw = cleanTokens.map((t) => t.text).join('');
  return {
    raw,
    tokens: cleanTokens,
    states,
    ...(playgroundCode ? { playgroundCode } : {}),
  };
}

const CHUNK_START_RE = /^\s*--\s*@chunk:\s*([A-Za-z0-9_-]+)\s*$/;
const CHUNK_END_RE = /^\s*--\s*@end\s*$/;

export function stripChunkMarkers(source: string): string {
  return source
    .split('\n')
    .filter((line) => !CHUNK_START_RE.test(line) && !CHUNK_END_RE.test(line))
    .join('\n')
    .trim();
}

export function sha256Hex(text: string): string {
  return crypto.createHash('sha256').update(text, 'utf8').digest('hex');
}

/**
 * Convert SubVerso extraction output into Panda's unified `ProofArtifact`.
 * Supports `-- @chunk: <name>` ... `-- @end` markers inside the Lean source,
 * and always emits a `"full"` chunk (with marker comments stripped).
 */
export function subversoToProofArtifact(
  extracted: SubVersoExtractOutput,
  options: ConvertSubVersoOptions,
): ProofArtifact {
  const root = normalizeRoot(extracted);
  const ctx: FlattenContext = { tokens: [], states: [] };
  flattenHighlighted(root, ctx);

  const lines = splitTokensByLine(ctx.tokens);
  const cleanFullCode = stripChunkMarkers(options.sourceText);

  const fullLines: ProofToken[][] = [];
  const chunkBuckets = new Map<string, ProofToken[][]>();
  let activeChunk: string | null = null;

  for (const line of lines) {
    const lineText = line.map((t) => t.text).join('');
    const startMatch = lineText.match(CHUNK_START_RE);
    if (startMatch) {
      activeChunk = startMatch[1];
      if (!chunkBuckets.has(activeChunk)) {
        chunkBuckets.set(activeChunk, []);
      }
      continue;
    }
    if (CHUNK_END_RE.test(lineText)) {
      activeChunk = null;
      continue;
    }
    fullLines.push(line);
    if (activeChunk) {
      chunkBuckets.get(activeChunk)!.push(line);
    }
  }

  const chunks: Record<string, ProofChunk> = {
    full: buildChunkFromLines(fullLines, ctx.states, cleanFullCode),
  };

  for (const [name, bucket] of chunkBuckets.entries()) {
    chunks[name] = buildChunkFromLines(bucket, ctx.states, cleanFullCode);
  }

  return {
    schemaVersion: 1,
    prover: 'lean4',
    version: options.version,
    sourcePath: options.sourcePath,
    sourceHash: sha256Hex(options.sourceText),
    chunks,
  };
}
