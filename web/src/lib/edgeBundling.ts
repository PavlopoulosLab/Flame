/**
 * Force-directed edge bundling (Holten & van Wijk 2009, "Force-directed edge bundling for graph
 * visualization", Computer Graphics Forum 28:983–990). Each edge becomes a polyline whose inner
 * points are pulled towards the matching points of compatible edges (similar direction, length
 * and position) while a spring keeps the polyline together. The result is the fully bundled
 * shape; `blendPath` mixes it with the straight edge, so a strength slider needs no recompute.
 */

export interface BundleInput { id: string | number; x1: number; y1: number; x2: number; y2: number }
/** Points of a bundled edge, x and y interleaved, from its source to its target. */
export type BundlePath = Float64Array

/** Larger networks are drawn unbundled (the work grows with the square of the edge count). */
export const MAX_BUNDLE_EDGES = 1500

const CYCLES = 5            // subdivision points double each cycle: 1, 2, 4, 8, 16
const ITERATIONS = 60       // in the first cycle; 2/3 as many in each next one
const STEP = 0.1            // first-cycle step (halved each cycle), in the normalised 0–1000 layout box
const SPRING = 0.1
const THRESHOLD = 0.35      // edges less compatible than this do not attract each other (Holten's 0.6 hardly bundles force-directed layouts)
const MAX_PARTNERS = 60     // the most compatible partners kept per edge (bounds the work)
const BOX = 1000
/** Edges shorter than this (in the 1000-unit box, well under a pixel) stay straight: their spring would be too
 *  stiff for the explicit update, and a partner's pull would blow them up into a loop. */
const MIN_LEN = 0.5
/** The spring moves a point at most half way to its neighbours' midpoint per step, so the update stays stable. */
const MAX_SPRING_STEP = 0.5

interface Edge { id: string | number; ax: number; ay: number; bx: number; by: number; len: number }

/** How compatible two edges are, 0–1: angle × scale × position × visibility (Holten's four measures). */
export function compatibility(p: Edge, q: Edge, threshold = THRESHOLD): number {
  const px = p.bx - p.ax, py = p.by - p.ay, qx = q.bx - q.ax, qy = q.by - q.ay
  const ca = Math.abs((px * qx + py * qy) / (p.len * q.len))
  if (ca < threshold) return 0
  const lavg = (p.len + q.len) / 2
  const cs = 2 / (lavg / Math.min(p.len, q.len) + Math.max(p.len, q.len) / lavg)
  const mpx = (p.ax + p.bx) / 2, mpy = (p.ay + p.by) / 2, mqx = (q.ax + q.bx) / 2, mqy = (q.ay + q.by) / 2
  const cp = lavg / (lavg + Math.hypot(mpx - mqx, mpy - mqy))
  if (ca * cs * cp < threshold) return 0
  return ca * cs * cp * Math.min(visibility(p, q), visibility(q, p))
}

/** How much of q, projected on p's line, overlaps p's middle (0 = q lies beside p's end). */
function visibility(p: Edge, q: Edge): number {
  const proj = (x: number, y: number) => {
    const dx = p.bx - p.ax, dy = p.by - p.ay
    const t = ((x - p.ax) * dx + (y - p.ay) * dy) / (dx * dx + dy * dy)
    return [p.ax + t * dx, p.ay + t * dy]
  }
  const [i0x, i0y] = proj(q.ax, q.ay), [i1x, i1y] = proj(q.bx, q.by)
  const span = Math.hypot(i1x - i0x, i1y - i0y)
  if (span === 0) return 0
  const mix = (i0x + i1x) / 2, miy = (i0y + i1y) / 2
  return Math.max(0, 1 - (2 * Math.hypot((p.ax + p.bx) / 2 - mix, (p.ay + p.by) / 2 - miy)) / span)
}

/** The polyline resampled to `n` points spaced evenly along its length (ends kept). */
function resample(pts: Float64Array, n: number): Float64Array {
  const m = pts.length / 2
  const seg: number[] = []
  let total = 0
  for (let i = 1; i < m; i++) { const d = Math.hypot(pts[2 * i] - pts[2 * i - 2], pts[2 * i + 1] - pts[2 * i - 1]); seg.push(d); total += d }
  const out = new Float64Array(n * 2)
  out[0] = pts[0]; out[1] = pts[1]; out[2 * n - 2] = pts[2 * m - 2]; out[2 * n - 1] = pts[2 * m - 1]
  if (total === 0) { for (let k = 1; k < n - 1; k++) { out[2 * k] = pts[0]; out[2 * k + 1] = pts[1] } return out }
  let s = 0, i = 0
  for (let k = 1; k < n - 1; k++) {
    const target = (total * k) / (n - 1)
    while (i < seg.length - 1 && s + seg[i] < target) { s += seg[i]; i++ }
    const t = seg[i] ? (target - s) / seg[i] : 0
    out[2 * k] = pts[2 * i] + t * (pts[2 * i + 2] - pts[2 * i])
    out[2 * k + 1] = pts[2 * i + 1] + t * (pts[2 * i + 3] - pts[2 * i + 1])
  }
  return out
}

/**
 * Bundle edges laid out at the given end points. Returns each edge's bundled polyline (17
 * points), or null when there are more than MAX_BUNDLE_EDGES edges. Self-loops and edges shorter
 * than MIN_LEN (nodes almost on top of each other) come back straight.
 */
export interface BundleSettings { cycles: number; iterations: number; step: number; spring: number; threshold: number }
export const BUNDLE_SETTINGS: BundleSettings = { cycles: CYCLES, iterations: ITERATIONS, step: STEP, spring: SPRING, threshold: THRESHOLD }

export function bundleEdges(input: BundleInput[], settings: Partial<BundleSettings> = {}): Map<string | number, BundlePath> | null {
  if (input.length > MAX_BUNDLE_EDGES) return null
  const cfg = { ...BUNDLE_SETTINGS, ...settings }
  // Work in a fixed box so the steps mean the same for every layout scale.
  let x0 = Infinity, y0 = Infinity, x1 = -Infinity, y1 = -Infinity
  for (const e of input) { x0 = Math.min(x0, e.x1, e.x2); y0 = Math.min(y0, e.y1, e.y2); x1 = Math.max(x1, e.x1, e.x2); y1 = Math.max(y1, e.y1, e.y2) }
  const k = BOX / Math.max(1e-9, Math.hypot(x1 - x0, y1 - y0))
  const edges: Edge[] = input.map((e) => {
    const ax = (e.x1 - x0) * k, ay = (e.y1 - y0) * k, bx = (e.x2 - x0) * k, by = (e.y2 - y0) * k
    return { id: e.id, ax, ay, bx, by, len: Math.hypot(bx - ax, by - ay) }
  })
  const live = edges.map((e, i) => (e.len > MIN_LEN ? i : -1)).filter((i) => i >= 0)

  // Compatible partners per edge, the most compatible first; `flip` pairs an edge with one drawn the other way.
  const partners: { j: number; flip: boolean }[][] = edges.map(() => [])
  const scored: { j: number; c: number }[][] = edges.map(() => [])
  for (let a = 0; a < live.length; a++) {
    for (let b = a + 1; b < live.length; b++) {
      const i = live[a], j = live[b]
      const c = compatibility(edges[i], edges[j], cfg.threshold)
      if (c >= cfg.threshold) { scored[i].push({ j, c }); scored[j].push({ j: i, c }) }
    }
  }
  for (const i of live) {
    const e = edges[i]
    partners[i] = scored[i].sort((p, q) => q.c - p.c).slice(0, MAX_PARTNERS).map(({ j }) => {
      const f = edges[j]
      return { j, flip: (e.bx - e.ax) * (f.bx - f.ax) + (e.by - e.ay) * (f.by - f.ay) < 0 }
    })
  }

  let pts: Float64Array[] = edges.map((e) => Float64Array.of(e.ax, e.ay, (e.ax + e.bx) / 2, (e.ay + e.by) / 2, e.bx, e.by))
  let inner = 1, iterations = cfg.iterations, step = cfg.step
  for (let cycle = 0; cycle < cfg.cycles; cycle++) {
    for (let it = 0; it < iterations; it++) {
      const next = pts.map((p) => p.slice())
      for (const i of live) {
        const p = pts[i], ks = Math.min(MAX_SPRING_STEP, (step * cfg.spring) / (edges[i].len * (inner + 1)))
        for (let s = 1; s <= inner; s++) {
          const x = p[2 * s], y = p[2 * s + 1]
          let fx = 0, fy = 0
          for (const { j, flip } of partners[i]) {
            const q = pts[j], t = flip ? inner + 1 - s : s
            const dx = q[2 * t] - x, dy = q[2 * t + 1] - y, d = Math.hypot(dx, dy)
            if (d > 1e-6) { fx += dx / d; fy += dy / d }
          }
          next[i][2 * s] = x + ks * (p[2 * s - 2] + p[2 * s + 2] - 2 * x) + step * fx
          next[i][2 * s + 1] = y + ks * (p[2 * s - 1] + p[2 * s + 3] - 2 * y) + step * fy
        }
      }
      pts = next
    }
    if (cycle < cfg.cycles - 1) {
      inner *= 2
      pts = pts.map((p) => resample(p, inner + 2))
      iterations = Math.max(1, Math.round(iterations * (2 / 3)))
      step /= 2
    }
  }
  // Light smoothing, then back to the layout's coordinates.
  const out = new Map<string | number, BundlePath>()
  edges.forEach((e, i) => {
    const p = pts[i], n = p.length / 2, q = new Float64Array(p.length)
    q.set(p)
    for (let pass = 0; pass < 2; pass++) {
      const r = q.slice()
      for (let s = 1; s < n - 1; s++) { q[2 * s] = (r[2 * s - 2] + 2 * r[2 * s] + r[2 * s + 2]) / 4; q[2 * s + 1] = (r[2 * s - 1] + 2 * r[2 * s + 1] + r[2 * s + 3]) / 4 }
    }
    for (let s = 0; s < n; s++) { q[2 * s] = q[2 * s] / k + x0; q[2 * s + 1] = q[2 * s + 1] / k + y0 }
    // Exact end points (no rounding drift), so the edge meets its nodes.
    const src = input[i]
    q[0] = src.x1; q[1] = src.y1; q[2 * n - 2] = src.x2; q[2 * n - 1] = src.y2
    out.set(e.id, q)
  })
  return out
}

/** The bundled polyline mixed with the straight edge: 0 = straight, 1 = fully bundled. */
export function blendPath(path: BundlePath, strength: number): Float64Array {
  const n = path.length / 2, out = new Float64Array(path.length)
  const ax = path[0], ay = path[1], bx = path[2 * n - 2], by = path[2 * n - 1]
  for (let s = 0; s < n; s++) {
    const t = s / (n - 1)
    out[2 * s] = ax + t * (bx - ax) + strength * (path[2 * s] - (ax + t * (bx - ax)))
    out[2 * s + 1] = ay + t * (by - ay) + strength * (path[2 * s + 1] - (ay + t * (by - ay)))
  }
  return out
}

/** A smooth SVG path through the points (quadratic curves between the midpoints). */
export function pathData(p: Float64Array): string {
  const n = p.length / 2
  const r = (x: number) => Math.round(x * 100) / 100
  if (n < 3) return `M${r(p[0])},${r(p[1])} L${r(p[2 * n - 2])},${r(p[2 * n - 1])}`
  let d = `M${r(p[0])},${r(p[1])}`
  for (let s = 1; s < n - 1; s++) d += ` Q${r(p[2 * s])},${r(p[2 * s + 1])} ${r((p[2 * s] + p[2 * s + 2]) / 2)},${r((p[2 * s + 1] + p[2 * s + 3]) / 2)}`
  return `${d} L${r(p[2 * n - 2])},${r(p[2 * n - 1])}`
}

/** The same curve on a canvas. */
export function tracePath(ctx: CanvasRenderingContext2D, p: Float64Array) {
  const n = p.length / 2
  ctx.moveTo(p[0], p[1])
  for (let s = 1; s < n - 1; s++) ctx.quadraticCurveTo(p[2 * s], p[2 * s + 1], (p[2 * s] + p[2 * s + 2]) / 2, (p[2 * s + 1] + p[2 * s + 3]) / 2)
  ctx.lineTo(p[2 * n - 2], p[2 * n - 1])
}
