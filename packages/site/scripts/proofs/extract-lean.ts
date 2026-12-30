import { execFileSync } from 'node:child_process';
import fs from 'node:fs';
import os from 'node:os';
import path from 'node:path';
import { fileURLToPath } from 'node:url';
import { subversoToProofArtifact, type SubVersoExtractOutput } from '../../src/lib/proofs/subverso.js';

const __dirname = path.dirname(fileURLToPath(import.meta.url));
const siteRoot = path.resolve(__dirname, '..', '..');
const repoRoot = path.resolve(siteRoot, '..', '..');
const leanProjectDir = path.join(repoRoot, 'proofs', 'lean');
const outProofDir = path.join(siteRoot, 'src', 'content', 'proofs');

interface ExtractArgs {
  moduleName: string;
  outName: string;
  rawJsonPath?: string;
}

function parseArgs(argv: string[]): ExtractArgs {
  let moduleName = '';
  let outName = '';
  let rawJsonPath: string | undefined;

  for (let i = 0; i < argv.length; i++) {
    const arg = argv[i];
    if (arg === '--module' || arg === '-m') {
      moduleName = argv[++i] ?? '';
    } else if (arg === '--out' || arg === '-o') {
      outName = argv[++i] ?? '';
    } else if (arg === '--from-json') {
      rawJsonPath = argv[++i];
    }
  }

  if (!moduleName) {
    console.error(
      'Usage: tsx scripts/proofs/extract-lean.ts --module <LeanModule> --out <slug> [--from-json <subverso.json>]',
    );
    process.exit(1);
  }

  if (!outName) {
    outName = moduleName
      .replace(/^BlogProofs\./, '')
      .replace(/\./g, '-')
      .replace(/([a-z0-9])([A-Z])/g, '$1-$2')
      .toLowerCase();
  }

  return { moduleName, outName, rawJsonPath };
}

function readLeanVersion(): string {
  const toolchainFile = path.join(leanProjectDir, 'lean-toolchain');
  if (fs.existsSync(toolchainFile)) {
    const raw = fs.readFileSync(toolchainFile, 'utf8').trim();
    const match = raw.match(/v?(\d+\.\d+\.\d+(?:-[A-Za-z0-9.]+)?)/);
    if (match) return `Lean ${match[1]}`;
  }
  return 'Lean 4';
}

function moduleToRelSourcePath(moduleName: string): string {
  return path.posix.join('proofs/lean', `${moduleName.replace(/\./g, '/')}.lean`);
}

function runSubVerso(moduleName: string): SubVersoExtractOutput {
  const tmpFile = path.join(os.tmpdir(), `subverso-${moduleName}-${Date.now()}.json`);
  try {
    execFileSync('lake', ['build', moduleName], {
      cwd: leanProjectDir,
      stdio: 'inherit',
    });
    execFileSync('lake', ['exe', 'subverso-extract-mod', moduleName, tmpFile], {
      cwd: leanProjectDir,
      stdio: 'inherit',
    });
    return JSON.parse(fs.readFileSync(tmpFile, 'utf8')) as SubVersoExtractOutput;
  } finally {
    if (fs.existsSync(tmpFile)) fs.unlinkSync(tmpFile);
  }
}

const args = parseArgs(process.argv.slice(2));
const relSourcePath = moduleToRelSourcePath(args.moduleName);
const absSourcePath = path.join(repoRoot, relSourcePath);

if (!fs.existsSync(absSourcePath)) {
  console.error(`Lean source file not found: ${absSourcePath}`);
  process.exit(1);
}

const sourceText = fs.readFileSync(absSourcePath, 'utf8');
const extracted: SubVersoExtractOutput = args.rawJsonPath
  ? (JSON.parse(fs.readFileSync(path.resolve(args.rawJsonPath), 'utf8')) as SubVersoExtractOutput)
  : runSubVerso(args.moduleName);

const artifact = subversoToProofArtifact(extracted, {
  version: readLeanVersion(),
  sourcePath: relSourcePath,
  sourceText,
});

fs.mkdirSync(outProofDir, { recursive: true });
const outFile = path.join(outProofDir, `${args.outName}.proof.json`);
fs.writeFileSync(outFile, JSON.stringify(artifact, null, 2) + '\n');
console.log(
  `Wrote ${path.relative(repoRoot, outFile)} (${Object.keys(artifact.chunks).length} chunks: ${Object.keys(artifact.chunks).join(', ')})`,
);
