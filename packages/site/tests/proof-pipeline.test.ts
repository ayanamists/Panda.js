import assert from 'node:assert/strict';
import fs from 'node:fs';
import path from 'node:path';
import test from 'node:test';
import { fileURLToPath } from 'node:url';
import { buildLean4WebUrl, validateProofArtifact } from '../src/lib/proofs/schema.js';
import {
  sha256Hex,
  stripChunkMarkers,
  subversoToProofArtifact,
  type SubVersoExtractOutput,
} from '../src/lib/proofs/subverso.js';

const siteRoot = path.resolve(path.dirname(fileURLToPath(import.meta.url)), '..');
const repoRoot = path.resolve(siteRoot, '..', '..');

test('subversoToProofArtifact slices named chunks and remaps tactic states', () => {
  const sourcePath = 'proofs/lean/BlogProofs/NatArithmetic.lean';
  const sourceText = fs.readFileSync(path.join(repoRoot, sourcePath), 'utf8');
  const fixture = JSON.parse(
    fs.readFileSync(path.join(siteRoot, 'tests/fixtures/nat-arithmetic.subverso.json'), 'utf8'),
  ) as SubVersoExtractOutput;

  const artifact = subversoToProofArtifact(fixture, {
    version: 'Lean 4.18.0',
    sourcePath,
    sourceText,
  });

  validateProofArtifact(artifact, 'test-artifact');
  assert.equal(artifact.prover, 'lean4');
  assert.equal(artifact.sourceHash, sha256Hex(sourceText));
  assert.deepEqual(Object.keys(artifact.chunks).sort(), [
    'add-comm',
    'add-zero',
    'check-demo',
    'full',
  ]);

  const addComm = artifact.chunks['add-comm'];
  assert.equal(addComm.states.length, 3);
  assert.match(addComm.raw, /theorem my_add_comm/);
  assert.doesNotMatch(addComm.raw, /@chunk/);
  assert.equal(addComm.states[1].goals[0]?.name, 'zero');
  assert.equal(addComm.states[2].goals[0]?.name, 'succ');
  assert.equal(addComm.states[2].goals[0]?.hypotheses.length, 2);

  const checkDemo = artifact.chunks['check-demo'];
  assert.equal(checkDemo.states.length, 1);
  assert.equal(checkDemo.states[0].messages[0]?.severity, 'info');
  assert.match(checkDemo.states[0].messages[0]?.text ?? '', /my_add_comm/);
});

test('stripChunkMarkers removes @chunk and @end lines cleanly', () => {
  const cleaned = stripChunkMarkers('-- @chunk: a\ntheorem x : True := trivial\n-- @end\n');
  assert.equal(cleaned, 'theorem x : True := trivial');
});

test('buildLean4WebUrl produces an encoded live.lean-lang.org link', () => {
  const url = buildLean4WebUrl('theorem t : 1 + 1 = 2 := rfl');
  assert.ok(url.startsWith('https://live.lean-lang.org/#code='));
  assert.equal(
    decodeURIComponent(url.replace('https://live.lean-lang.org/#code=', '')),
    'theorem t : 1 + 1 = 2 := rfl',
  );
});
