/**
 * Mathematical Geometry Engine for Bohemian Folio
 *
 * Every decorative curve, corner flourish, wallpaper tiling, section divider,
 * and architectural card frame on the site is computed deterministically from
 * closed-form mathematical equations:
 *
 *   1. Golden Ratio (φ = (1 + √5) / 2) & Logarithmic Spiral (Spira Mirabilis)
 *   2. Rhodonea (Rose Curves): r(θ) = a · cos(kθ)
 *   3. Guilloché Harmonic Rings & Braids: r(θ) = R₀ + A₁ cos(nθ) + A₂ cos(2nθ)
 *   4. Astroid (4-cusped Hypocycloid): x = a cos³t, y = a sin³t
 *   5. Lemniscate of Bernoulli: (x² + y²)² = 2a²(x² - y²)
 *   6. Gaussian-Damped Harmonic Wavelets: y(x) = A · exp(-x² / 2σ²) · sin(ωx + ψ)
 *   7. Wallpaper Group p4m Ogee Cosine Lattice: y = (L/4)(1 - cos(2πx/L))
 *   8. Compass-Constructed Pointed Arch (intersecting arcs of golden radius R = φ·w/2)
 */

export const PHI = (1 + Math.sqrt(5)) / 2; // 1.6180339887...
export const GOLDEN_SPIRAL_B = (2 / Math.PI) * Math.log(PHI); // r multiplies by φ every π/2

export interface Point {
  x: number;
  y: number;
}

const fmt = (n: number): string => (Math.abs(n) < 1e-4 ? '0' : Number(n.toFixed(2)).toString());

/** Convert sampled points into a clean SVG polyline path (`M ... L ... [Z]`). */
export function pointsToPath(pts: Point[], closed = false): string {
  if (pts.length === 0) return '';
  let d = `M${fmt(pts[0].x)} ${fmt(pts[0].y)}`;
  for (let i = 1; i < pts.length; i++) {
    d += `L${fmt(pts[i].x)} ${fmt(pts[i].y)}`;
  }
  return closed ? `${d}Z` : d;
}

/** Sample a parametric curve `fn(t)` over `[t0, t1]` with `steps` segments. */
export function sampleParametric(
  fn: (t: number) => Point,
  t0: number,
  t1: number,
  steps: number,
  closed = false,
): string {
  const pts: Point[] = [];
  const count = closed ? steps : steps + 1;
  for (let i = 0; i < count; i++) {
    const t = t0 + ((t1 - t0) * i) / steps;
    pts.push(fn(t));
  }
  return pointsToPath(pts, closed);
}

/* ============================================================================
   PRIMITIVE MATHEMATICAL CURVES
   ============================================================================ */

/**
 * Rhodonea (Rose Curve): r(θ) = a · cos(kθ)
 * Even integer k yields 2k petals; odd integer k yields k petals over [0, π].
 */
export function rhodoneaPath(
  cx: number,
  cy: number,
  a: number,
  k: number,
  rotation = 0,
  steps = 192,
): string {
  const period = k % 2 === 0 ? Math.PI * 2 : Math.PI;
  return sampleParametric(
    (t) => {
      const r = a * Math.cos(k * t);
      const angle = t + rotation;
      return { x: cx + r * Math.cos(angle), y: cy + r * Math.sin(angle) };
    },
    0,
    period,
    steps,
    true,
  );
}

/**
 * Guilloché Harmonic Ring (Engine-Turned Rosette):
 * r(θ) = R₀ + A₁ cos(nθ + phase) + A₂ cos(2nθ + 2·phase)
 */
export function guillocheRingPath(
  cx: number,
  cy: number,
  r0: number,
  a1: number,
  n: number,
  phase = 0,
  a2 = 0,
  steps = 240,
): string {
  return sampleParametric(
    (t) => {
      const r = r0 + a1 * Math.cos(n * t + phase) + a2 * Math.cos(2 * n * t + 2 * phase);
      return { x: cx + r * Math.cos(t), y: cy + r * Math.sin(t) };
    },
    0,
    Math.PI * 2,
    steps,
    true,
  );
}

/**
 * Quarter-Astroid (4-cusped Hypocycloid):
 * x(t) = ox + a cos³(t),  y(t) = oy + a sin³(t),  t ∈ [0, π/2]
 * Curves gracefully inward toward corner (ox, oy).
 */
export function quarterAstroidPath(ox: number, oy: number, a: number, steps = 48): string {
  return sampleParametric(
    (t) => ({
      x: ox + a * Math.cos(t) ** 3,
      y: oy + a * Math.sin(t) ** 3,
    }),
    0,
    Math.PI / 2,
    steps,
    false,
  );
}

/**
 * Logarithmic Spiral (Spira Mirabilis): r(θ) = a · exp(b · θ)
 */
export function logSpiralPath(
  cx: number,
  cy: number,
  a: number,
  b: number,
  t0: number,
  t1: number,
  rotation = 0,
  mirrorX = false,
  steps = 96,
): string {
  const sx = mirrorX ? -1 : 1;
  return sampleParametric(
    (t) => {
      const r = a * Math.exp(b * t);
      const ang = t + rotation;
      return { x: cx + sx * r * Math.cos(ang), y: cy + r * Math.sin(ang) };
    },
    t0,
    t1,
    steps,
    false,
  );
}

/**
 * Lemniscate of Bernoulli:
 * x(t) = cx + a·√2·cos(t) / (1 + sin²(t))
 * y(t) = cy + a·√2·sin(t)·cos(t) / (1 + sin²(t))
 */
export function lemniscatePath(cx: number, cy: number, a: number, steps = 144): string {
  const s = a * Math.SQRT2;
  return sampleParametric(
    (t) => {
      const sinT = Math.sin(t);
      const cosT = Math.cos(t);
      const denom = 1 + sinT * sinT;
      return {
        x: cx + (s * cosT) / denom,
        y: cy + (s * sinT * cosT) / denom,
      };
    },
    0,
    Math.PI * 2,
    steps,
    true,
  );
}

/**
 * Superellipse (Lamé Curve): |x/rx|^n + |y/ry|^n = 1
 * n < 1 produces concave star-astroids; n = 2 produces ellipses; n > 2 squircles.
 */
export function superellipsePath(
  cx: number,
  cy: number,
  rx: number,
  ry: number,
  n: number,
  steps = 128,
): string {
  const exp = 2 / n;
  return sampleParametric(
    (t) => {
      const ct = Math.cos(t);
      const st = Math.sin(t);
      return {
        x: cx + rx * Math.sign(ct) * Math.abs(ct) ** exp,
        y: cy + ry * Math.sign(st) * Math.abs(st) ** exp,
      };
    },
    0,
    Math.PI * 2,
    steps,
    true,
  );
}

/* ============================================================================
   COMPOSITE BOHEMIAN ARCHITECTURAL ORNAMENTS
   ============================================================================ */

/**
 * 1. Homepage Title Crown (viewBox 0 0 680 96)
 * Combines:
 *  - Gaussian-bell architectural canopy + dual counter-phase damped guilloché ribbons
 *  - Central 8-fold Engine-Turned Guilloché Rosette + 8-petal Rhodonea core
 *  - Symmetrical pair of Golden Logarithmic Spiral volutes
 *  - Flanking 4-petal Rhodonea garnet blossoms at wave antinodes
 */
export interface BohemianCrownGeometry {
  canopyOuter: string;
  canopyInner: string;
  guillocheRibbonA: string;
  guillocheRibbonB: string;
  spiralLeft: string;
  spiralRight: string;
  medallionOuter: string;
  medallionBraidA: string;
  medallionBraidB: string;
  medallionCoreStar: string;
  flankingRoses: string[];
  accentNodes: Point[];
}

export function generateBohemianCrown(): BohemianCrownGeometry {
  const cx = 340;
  const cy = 44;

  // Arch bell curve: y_arch(u) = 82 - 48 * exp(-(u/182)^2)
  const archY = (u: number) => 82 - 48 * Math.exp(-((u / 182) ** 2));

  const canopyOuter = sampleParametric(
    (u) => ({ x: cx + u, y: archY(u) - 10 * Math.exp(-((u / 145) ** 2)) }),
    -304,
    304,
    180,
  );

  const canopyInner = sampleParametric(
    (u) => ({ x: cx + u, y: archY(u) + 5.5 * Math.exp(-((u / 220) ** 2)) }),
    -276,
    276,
    160,
  );

  // Braided Gaussian-damped sinusoidal guilloché ribbons emerging from u = ±30..±290
  const buildRibbon = (sign: 1 | -1, phase: number, amp: number): string => {
    const seg = (dir: 1 | -1) =>
      sampleParametric(
        (s) => {
          const u = dir * s;
          const env = Math.exp(-(((s - 122) / 96) ** 2));
          const wave = sign * amp * env * Math.sin((2 * Math.PI * (s - 30)) / 88 + phase);
          return { x: cx + u, y: archY(u) + wave };
        },
        30,
        292,
        110,
      );
    return `${seg(-1)} ${seg(1)}`;
  };

  const guillocheRibbonA = buildRibbon(1, 0, 7.2);
  const guillocheRibbonB = buildRibbon(-1, Math.PI / 3, 5.4);

  // Pair of golden logarithmic volutes uncurling cleanly under the rosette shoulders
  const spiralLeft = logSpiralPath(cx - 56, 54, 1.5, 0.255, 0, Math.PI * 2.85, 0.35, true, 84);
  const spiralRight = logSpiralPath(cx + 56, 54, 1.5, 0.255, 0, Math.PI * 2.85, 0.35, false, 84);

  // Central Prague Watchmaker's Guilloché Rosette
  const medallionOuter = guillocheRingPath(cx, cy, 23.5, 2.2, 8, 0, 0.55, 220);
  const medallionBraidA = guillocheRingPath(cx, cy, 17.5, 2.9, 8, 0, 0, 200);
  const medallionBraidB = guillocheRingPath(cx, cy, 17.5, 2.9, 8, Math.PI, 0, 200);
  const medallionCoreStar = rhodoneaPath(cx, cy, 11.2, 4, 0, 180);

  // Small 4-petal Rhodonea blossoms placed at exact harmonic antinodes
  const rosePositions = [
    { u: -94, r: 5.2, rot: Math.PI / 4 },
    { u: 94, r: 5.2, rot: Math.PI / 4 },
    { u: -182, r: 4.1, rot: 0 },
    { u: 182, r: 4.1, rot: 0 },
  ];
  const flankingRoses = rosePositions.map(({ u, r, rot }) =>
    rhodoneaPath(cx + u, archY(u), r, 2, rot, 96),
  );

  const accentNodes: Point[] = [-240, -138, 138, 240].map((u) => ({
    x: cx + u,
    y: archY(u),
  }));

  return {
    canopyOuter,
    canopyInner,
    guillocheRibbonA,
    guillocheRibbonB,
    spiralLeft,
    spiralRight,
    medallionOuter,
    medallionBraidA,
    medallionBraidB,
    medallionCoreStar,
    flankingRoses,
    accentNodes,
  };
}

/**
 * 2. Folio Corner Flourish (viewBox 0 0 60 60, top-left origin; mirrored for TR/BL/BR)
 * Combines:
 *  - Concentric Quarter-Astroids (a₁ = 46, a₂ = 46 / φ ≈ 28.4)
 *  - Golden-Ratio Twin Logarithmic Spirals flanking the 45° symmetry diagonal
 *  - 4-Petal Rhodonea garnet jewel at the astroid focal point
 */
export interface CornerFlourishGeometry {
  astroidOuter: string;
  astroidInner: string;
  spiralTop: string;
  spiralLeft: string;
  cornerRose: string;
  focal: Point;
}

export function generateCornerFlourish(): CornerFlourishGeometry {
  const ox = 1.5;
  const oy = 1.5;
  const a1 = 46;
  const a2 = a1 / PHI; // ≈ 28.43

  const astroidOuter = quarterAstroidPath(ox, oy, a1, 56);
  const astroidInner = quarterAstroidPath(ox, oy, a2, 48);

  // Twin logarithmic spirals symmetric about the y = x diagonal
  const spiralTop = logSpiralPath(21, 10.5, 1.15, 0.25, 0, Math.PI * 2.45, Math.PI * 0.15, false, 72);
  // Exact diagonal reflection (x, y) -> (y, x)
  const spiralLeft = sampleParametric(
    (t) => {
      const r = 1.15 * Math.exp(0.25 * t);
      const ang = t + Math.PI * 0.15;
      const sx = 21 + r * Math.cos(ang);
      const sy = 10.5 + r * Math.sin(ang);
      return { x: sy, y: sx };
    },
    0,
    Math.PI * 2.45,
    72,
  );

  // Astroid midpoint on y = x occurs at t = π/4: ox + a2 * (√2/2)³
  const diag = ox + a2 * Math.SQRT1_2 ** 3;
  const focal: Point = { x: Number(diag.toFixed(2)), y: Number(diag.toFixed(2)) };
  const cornerRose = rhodoneaPath(focal.x, focal.y, 4.9, 2, Math.PI / 4, 96);

  return {
    astroidOuter,
    astroidInner,
    spiralTop,
    spiralLeft,
    cornerRose,
    focal,
  };
}

/**
 * 3. Section Divider & Colophon Crest (Lemniscate of Bernoulli + Damped Guilloché Braid)
 */
export interface DividerGeometry {
  lemniscate: string;
  centerRose: string;
  braidUpper: string;
  braidLower: string;
  leftNodes: Point[];
  rightNodes: Point[];
}

export function generateOrnamentDivider(): DividerGeometry {
  const cx = 180;
  const cy = 16;

  const lemniscate = lemniscatePath(cx, cy, 18.5, 128);
  const centerRose = rhodoneaPath(cx, cy, 7.2, 4, 0, 128);

  // Gaussian-damped braided guilloché wavelets over u ∈ [28, 168] mirrored on both sides
  const buildWave = (phase: number, amp: number) => {
    const half = (dir: 1 | -1) =>
      sampleParametric(
        (s) => {
          const env = Math.exp(-(((s - 64) / 48) ** 2));
          const y = cy + amp * env * Math.sin((2 * Math.PI * (s - 28)) / 42 + phase);
          return { x: cx + dir * s, y };
        },
        28,
        168,
        84,
      );
    return `${half(-1)} ${half(1)}`;
  };

  const braidUpper = buildWave(0, 6.2);
  const braidLower = buildWave(Math.PI, 6.2);

  const offsets = [49, 91];
  const leftNodes = offsets.map((s) => ({ x: cx - s, y: cy }));
  const rightNodes = offsets.map((s) => ({ x: cx + s, y: cy }));

  return {
    lemniscate,
    centerRose,
    braidUpper,
    braidLower,
    leftNodes,
    rightNodes,
  };
}

/**
 * 4. Concave-Notched Cartouche Corner Geometry for Folio Cards (viewBox 0 0 24 24)
 * Uses a Quarter-Astroid + Golden-Ratio inset circular involution arc (r = 16, r/φ ≈ 9.9).
 */
export interface CardCornerGeometry {
  outerNotch: string;
  innerNotch: string;
  jewelStar: string;
}

export function generateCardCartoucheCorner(): CardCornerGeometry {
  // Quarter-astroid notch from (18, 0.75) to (0.75, 18)
  const outerNotch = quarterAstroidPath(0.75, 0.75, 17.25, 32);
  // Golden-ratio concentric inner notch
  const innerNotch = quarterAstroidPath(0.75, 0.75, 17.25 / PHI, 28);
  // Tiny 4-cusped superellipse (n = 0.65) jewel sitting inside the notch pocket
  const jewelStar = superellipsePath(4.5, 4.5, 2.5, 2.5, 0.65, 40);
  return { outerNotch, innerNotch, jewelStar };
}

/**
 * 5. Compass-Constructed Pointed Gothic/Bohemian Arch (for QuoteCard Portraits)
 *
 * Classical straightedge-and-compass construction on box (w × h):
 *   Springing height y_s = h * (1 - 1 / φ²)  (derived from golden ratio!)
 *   Arc radius R = w * 0.92 (lancet pointed arch — smoother than equilateral, unmistakably Prague)
 *   Left arc centered at (w - R, y_s) meets Right arc centered at (R, y_s) at apex (w/2, y_apex).
 */
export interface PointedArchGeometry {
  clipPath: string;
  outerFrame: string;
  innerFrame: string;
  apex: Point;
  springY: number;
}

export function generatePointedArch(w = 120, h = 152): PointedArchGeometry {
  const buildArch = (inset: number): { d: string; apexY: number; springY: number } => {
    const xL = inset;
    const xR = w - inset;
    const span = xR - xL;
    const yTop = inset;
    const yBottom = h - inset;
    // Golden-ratio arch rise: h_a = span / φ (exceeds semicircle span/2 -> true pointed lancet arch)
    const rise = span / PHI;
    const springY = yTop + rise;
    // Exact compass radius passing through (xL, springY) and apex (w/2, yTop):
    // (R - span/2)² + rise² = R²  =>  R = span/4 + rise²/span
    const R = span / 4 + (rise * rise) / span;

    const pts: Point[] = [
      { x: xL, y: yBottom },
      { x: xL, y: springY },
    ];

    // Left arc centered at (xL + R, springY), sweeping clockwise upward from -π to atan2(-rise, w/2 - cxRight)
    const cxRight = xL + R;
    const aStartL = -Math.PI;
    const aEndL = Math.atan2(yTop - springY, w / 2 - cxRight);
    const steps = 32;
    for (let i = 1; i <= steps; i++) {
      const a = aStartL + ((aEndL - aStartL) * i) / steps;
      pts.push({ x: cxRight + R * Math.cos(a), y: springY + R * Math.sin(a) });
    }

    // Right arc centered at (xR - R, springY), sweeping clockwise downward from atan2(-rise, w/2 - cxLeft) to 0
    const cxLeft = xR - R;
    const aStartR = Math.atan2(yTop - springY, w / 2 - cxLeft);
    const aEndR = 0;
    for (let i = 1; i <= steps; i++) {
      const a = aStartR + ((aEndR - aStartR) * i) / steps;
      pts.push({ x: cxLeft + R * Math.cos(a), y: springY + R * Math.sin(a) });
    }

    pts.push({ x: xR, y: yBottom });
    return { d: pointsToPath(pts, true), apexY: yTop, springY };
  };

  const outer = buildArch(2);
  const inner = buildArch(6);
  const clip = buildArch(7);

  return {
    clipPath: clip.d,
    outerFrame: outer.d,
    innerFrame: inner.d,
    apex: { x: w / 2, y: outer.apexY },
    springY: outer.springY,
  };
}

/**
 * 6. Exact Wallpaper Group p4m Bohemian Damask Tile (L × L)
 *
 * Constructed from:
 *  - Periodic C∞ Cosine Ogee Lattice: y = (L/4)(1 - cos(2πx/L)), reflected across
 *    all 4 symmetry axes of dihedral group D₄ so adjacent tiles meet with C∞ smoothness.
 *  - 8-petal Rhodonea + Guilloché ring at the center 4-fold point (L/2, L/2).
 *  - 4-cusped Astroid stars at the 4 corner 4-fold points (0,0), (L,0), (0,L), (L,L).
 */
export function generateP4mDamaskDataUri(colors: {
  ogee: string;
  braid: string;
  rosette: string;
  dot: string;
}): string {
  const L = 104;
  const half = L / 2;

  // Periodic cosine ogee waves (horizontal pair + 90°-rotated vertical pair)
  const ogeeTop = sampleParametric(
    (x) => ({ x, y: (L / 4) * (1 - Math.cos((2 * Math.PI * x) / L)) }),
    0,
    L,
    48,
  );
  const ogeeBot = sampleParametric(
    (x) => ({ x, y: L - (L / 4) * (1 - Math.cos((2 * Math.PI * x) / L)) }),
    0,
    L,
    48,
  );
  const ogeeLeft = sampleParametric(
    (y) => ({ x: (L / 4) * (1 - Math.cos((2 * Math.PI * y) / L)), y }),
    0,
    L,
    48,
  );
  const ogeeRight = sampleParametric(
    (y) => ({ x: L - (L / 4) * (1 - Math.cos((2 * Math.PI * y) / L)), y }),
    0,
    L,
    48,
  );

  // Center 4-fold rotation rosette (L/2, L/2)
  const centerRose = rhodoneaPath(half, half, 13.5, 4, 0, 96);
  const centerRing = guillocheRingPath(half, half, 16, 1.8, 8, 0, 0, 96);

  // Corner 4-fold astroid stars (repeated at all 4 corners for seamless tiling)
  const cornerAstroids = [
    [0, 0],
    [L, 0],
    [0, L],
    [L, L],
  ]
    .map(([cx, cy]) => superellipsePath(cx, cy, 12, 12, 0.66, 48))
    .join(' ');

  const svg =
    `<svg xmlns='http://www.w3.org/2000/svg' width='${L}' height='${L}' viewBox='0 0 ${L} ${L}'>` +
    `<g fill='none' stroke-linecap='round' stroke-linejoin='round'>` +
    `<path d='${ogeeTop} ${ogeeBot}' stroke='${colors.ogee}' stroke-width='0.9'/>` +
    `<path d='${ogeeLeft} ${ogeeRight}' stroke='${colors.braid}' stroke-width='0.7' opacity='0.82'/>` +
    `<path d='${centerRing}' stroke='${colors.braid}' stroke-width='0.65' opacity='0.78'/>` +
    `<path d='${centerRose}' stroke='${colors.rosette}' stroke-width='0.8'/>` +
    `<path d='${cornerAstroids}' stroke='${colors.ogee}' stroke-width='0.75' opacity='0.85'/>` +
    `<circle cx='${half}' cy='${half}' r='2' fill='${colors.dot}'/>` +
    `<circle cx='0' cy='0' r='2' fill='${colors.dot}'/>` +
    `<circle cx='${L}' cy='0' r='2' fill='${colors.dot}'/>` +
    `<circle cx='0' cy='${L}' r='2' fill='${colors.dot}'/>` +
    `<circle cx='${L}' cy='${L}' r='2' fill='${colors.dot}'/>` +
    `</g></svg>`;

  return `url("data:image/svg+xml,${encodeURIComponent(svg)}")`;
}
