export type ProverKind = 'lean4' | 'agda' | 'rocq';

export type ProofTokenKind =
  | 'keyword'
  | 'type'
  | 'ctor'
  | 'func'
  | 'bound'
  | 'tactic'
  | 'string'
  | 'comment'
  | 'sort'
  | 'operator'
  | 'plain';

export interface ProofTokenRef {
  /** Local anchor ID within the same document/chunk */
  id?: string;
  /** External documentation URL (e.g. Mathlib4 / agda-stdlib / Rocq docs) */
  url?: string;
}

export interface ProofToken {
  text: string;
  kind: ProofTokenKind;
  /** Definition anchor ID emitted on the token span/link */
  defId?: string;
  /** Jump-to-definition target */
  ref?: ProofTokenRef;
  /** Type signature or docstring shown on hover */
  hover?: string;
  /** Index into ProofChunk.states for interactive tactic/goal inspection */
  stateId?: number;
}

export interface ProofHypothesis {
  names: string[];
  type: string;
  value?: string;
}

export interface ProofGoal {
  name?: string;
  goalPrefix?: string;
  hypotheses: ProofHypothesis[];
  conclusion: string;
}

export interface ProofMessage {
  severity: 'info' | 'warning' | 'error';
  text: string;
}

export interface ProofState {
  /** Optional 1-indexed line label inside the chunk */
  line?: number;
  /** Short snippet of the tactic/sentence that produced this state */
  tactic?: string;
  goals: ProofGoal[];
  messages: ProofMessage[];
}

export interface ProofChunk {
  /** Plain source text of this chunk (for copying) */
  raw: string;
  /** Semantic token stream */
  tokens: ProofToken[];
  /** Proof states / compiler outputs indexed by ProofToken.stateId */
  states: ProofState[];
  /** Optional standalone code for Lean4Web ("Open in Lean4Web") */
  playgroundCode?: string;
}

export interface ProofArtifact {
  schemaVersion: 1;
  prover: ProverKind;
  /** Human-readable toolchain version, e.g. "Lean 4.18.0" */
  version: string;
  /** Repository-relative source path, e.g. "proofs/lean/BlogProofs/NatArithmetic.lean" */
  sourcePath: string;
  /** SHA-256 hex digest of sourcePath content */
  sourceHash: string;
  /** Named proof chunks referenced from Markdown posts */
  chunks: Record<string, ProofChunk>;
}

const VALID_PROVERS = new Set<ProverKind>(['lean4', 'agda', 'rocq']);
const VALID_TOKEN_KINDS = new Set<ProofTokenKind>([
  'keyword',
  'type',
  'ctor',
  'func',
  'bound',
  'tactic',
  'string',
  'comment',
  'sort',
  'operator',
  'plain',
]);

export function validateProofArtifact(data: unknown, label = 'proof artifact'): ProofArtifact {
  if (!data || typeof data !== 'object') {
    throw new Error(`${label}: expected JSON object`);
  }
  const obj = data as Record<string, unknown>;
  if (obj.schemaVersion !== 1) {
    throw new Error(`${label}: unsupported schemaVersion ${String(obj.schemaVersion)}`);
  }
  if (!VALID_PROVERS.has(obj.prover as ProverKind)) {
    throw new Error(`${label}: invalid prover "${String(obj.prover)}"`);
  }
  if (typeof obj.version !== 'string' || !obj.version.trim()) {
    throw new Error(`${label}: missing version`);
  }
  if (typeof obj.sourcePath !== 'string' || !obj.sourcePath.trim()) {
    throw new Error(`${label}: missing sourcePath`);
  }
  if (typeof obj.sourceHash !== 'string' || !/^[a-f0-9]{64}$/.test(obj.sourceHash)) {
    throw new Error(`${label}: invalid sha256 sourceHash`);
  }
  if (!obj.chunks || typeof obj.chunks !== 'object') {
    throw new Error(`${label}: missing chunks map`);
  }

  for (const [chunkName, rawChunk] of Object.entries(obj.chunks as Record<string, unknown>)) {
    if (!rawChunk || typeof rawChunk !== 'object') {
      throw new Error(`${label}: chunk "${chunkName}" is not an object`);
    }
    const chunk = rawChunk as Record<string, unknown>;
    if (typeof chunk.raw !== 'string') {
      throw new Error(`${label}: chunk "${chunkName}" missing raw string`);
    }
    if (!Array.isArray(chunk.tokens)) {
      throw new Error(`${label}: chunk "${chunkName}" missing tokens array`);
    }
    if (!Array.isArray(chunk.states)) {
      throw new Error(`${label}: chunk "${chunkName}" missing states array`);
    }
    for (const token of chunk.tokens as Array<Record<string, unknown>>) {
      if (typeof token.text !== 'string' || !VALID_TOKEN_KINDS.has(token.kind as ProofTokenKind)) {
        throw new Error(`${label}: invalid token in chunk "${chunkName}"`);
      }
      if (
        token.stateId !== undefined &&
        (typeof token.stateId !== 'number' ||
          token.stateId < 0 ||
          token.stateId >= chunk.states.length)
      ) {
        throw new Error(`${label}: out-of-range stateId ${String(token.stateId)} in chunk "${chunkName}"`);
      }
    }
  }

  return data as ProofArtifact;
}

export function buildLean4WebUrl(code: string): string {
  return `https://live.lean-lang.org/#code=${encodeURIComponent(code.trim())}`;
}
