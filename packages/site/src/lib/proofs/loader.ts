import fs from 'node:fs';
import path from 'node:path';
import { validateProofArtifact, type ProofArtifact, type ProofChunk } from './schema.js';

const artifactCache = new Map<string, ProofArtifact>();

export function resolveProofDir(siteRoot?: string): string {
  const base = siteRoot ?? process.cwd();
  const candidate = path.join(base, 'src', 'content', 'proofs');
  if (fs.existsSync(candidate)) return candidate;
  const monorepoCandidate = path.join(base, 'packages', 'site', 'src', 'content', 'proofs');
  if (fs.existsSync(monorepoCandidate)) return monorepoCandidate;
  return candidate;
}

export function loadProofArtifact(src: string, siteRoot?: string): ProofArtifact {
  const cleanName = src.endsWith('.proof.json') ? src : `${src}.proof.json`;
  const dir = resolveProofDir(siteRoot);
  const fullPath = path.join(dir, cleanName);

  const stat = fs.statSync(fullPath);
  const cacheKey = `${fullPath}:${stat.mtimeMs}`;
  const cached = artifactCache.get(cacheKey);
  if (cached) return cached;

  const parsed = JSON.parse(fs.readFileSync(fullPath, 'utf8'));
  const artifact = validateProofArtifact(parsed, cleanName);
  artifactCache.set(cacheKey, artifact);
  return artifact;
}

export function loadProofChunk(
  src: string,
  chunkName = 'full',
  siteRoot?: string,
): { artifact: ProofArtifact; chunk: ProofChunk; chunkName: string } {
  const artifact = loadProofArtifact(src, siteRoot);
  const chunk = artifact.chunks[chunkName];
  if (!chunk) {
    const available = Object.keys(artifact.chunks).join(', ');
    throw new Error(
      `Proof "${src}" does not contain chunk "${chunkName}". Available chunks: ${available}`,
    );
  }
  return { artifact, chunk, chunkName };
}
