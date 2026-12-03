import { describe, expect, it } from 'vitest'
import { bundleEdges } from './edgeBundling'

// Review 2026-12-03 (networks): an edge between two nodes almost on top of each other came back as a long loop,
// because its spring step (0.005 / length in the first cycle) made the explicit update unstable.
const farthest = (p: Float64Array, e: { x1: number; y1: number; x2: number; y2: number }) => {
  let d = 0
  for (let s = 0; s < p.length / 2; s++) d = Math.max(d, Math.min(Math.hypot(p[2 * s] - e.x1, p[2 * s + 1] - e.y1), Math.hypot(p[2 * s] - e.x2, p[2 * s + 1] - e.y2)))
  return d
}

describe('edge bundling of very short edges', () => {
  for (const len of [0.0001, 0.001, 0.003, 0.004, 0.01, 0.1]) {
    it(`keeps two linked nodes ${len} apart on a dot, not a loop`, () => {
      const short = [
        { id: 's1', x1: 500, y1: 500, x2: 500 + len, y2: 500 },
        { id: 's2', x1: 500, y1: 500.001, x2: 500 + len, y2: 500.001 },
      ]
      const b = bundleEdges([{ id: 'long', x1: 0, y1: 0, x2: 1000, y2: 0 }, ...short])!
      for (const e of short) {
        const p = b.get(e.id)!
        expect([...p].every(Number.isFinite)).toBe(true)
        expect(farthest(p, e)).toBeLessThan(1)
      }
    })
  }

  it('stays stable with a stiff spring (the spring step is clamped)', () => {
    const edges = Array.from({ length: 6 }, (_, i) => ({ id: i, x1: 0, y1: i * 2, x2: 4, y2: i * 2 + 1 }))
    edges.push({ id: 6, x1: 0, y1: 0, x2: 1000, y2: 0 })
    const b = bundleEdges(edges, { spring: 50, step: 1 })!
    for (const e of edges) {
      const p = b.get(e.id)!
      expect([...p].every(Number.isFinite)).toBe(true)
      for (let s = 0; s < p.length / 2; s++) {
        expect(p[2 * s]).toBeGreaterThan(-50); expect(p[2 * s]).toBeLessThan(1050)
        expect(p[2 * s + 1]).toBeGreaterThan(-50); expect(p[2 * s + 1]).toBeLessThan(60)
      }
    }
  })
})
