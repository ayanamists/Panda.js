import fs from 'node:fs';
import path from 'node:path';
import { fileURLToPath } from 'node:url';
import { validateProofArtifact } from '../../src/lib/proofs/schema.js';
import { sha256Hex } from '../../src/lib/proofs/subverso.js';

const __dirname = path.dirname(fileURLToPath(import.meta.url));
const siteRoot = path.resolve(__dirname, '..', '..');
const repoRoot = path.resolve(siteRoot, '..', '..');
const proofDir = path.join(siteRoot, 'src', 'content', 'proofs');

if (!fs.existsSync(proofDir)) {
  console.log('No proof artifacts directory found; nothing to check.');
  process.exit(0);
}

const files = fs
  .readdirSync(proofDir)
  .filter((f) => f.endsWith('.proof.json'))
  .sort();

let failed = false;

for (const file of files) {
  const fullPath = path.join(proofDir, file);
  try {
    const raw = JSON.parse(fs.readFileSync(fullPath, 'utf8'));
    const artifact = validateProofArtifact(raw, file);

    const srcFile = path.join(repoRoot, artifact.sourcePath);
    if (!fs.existsSync(srcFile)) {
      console.error(`✗ ${file}: sourcePath missing (${artifact.sourcePath})`);
      failed = true;
      continue;
    }

    const currentHash = sha256Hex(fs.readFileSync(srcFile, 'utf8'));
    if (currentHash !== artifact.sourceHash) {
      console.error(
        `✗ ${file}: stale proof artifact! Source ${artifact.sourcePath} changed (expected ${artifact.sourceHash.slice(0, 12)}, got ${currentHash.slice(0, 12)}). Re-run extraction.`,
      );
      failed = true;
      continue;
    }

    console.log(
      `✓ ${file} (${artifact.version}, ${Object.keys(artifact.chunks).length} chunks, hash ok)`,
    );
  } catch (err) {
    console.error(`✗ ${file}: ${(err as Error).message}`);
    failed = true;
  }
}

if (failed) {
  process.exit(1);
}
console.log(`Checked ${files.length} proof artifact(s).`);
