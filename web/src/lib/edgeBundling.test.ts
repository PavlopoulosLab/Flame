import { describe, expect, it } from 'vitest'
import { MAX_BUNDLE_EDGES, blendPath, bundleEdges, pathData } from './edgeBundling'

const mid = (p: Float64Array) => {
  const n = p.length / 2, a = Math.floor((n - 1) / 2), b = Math.ceil((n - 1) / 2)
  return [(p[2 * a] + p[2 * b]) / 2, (p[2 * a + 1] + p[2 * b + 1]) / 2]
}

describe('force-directed edge bundling', () => {
  // Six near-parallel edges 6 px apart, one running the other way, one across them, one self-loop.
  const edges = [
    ...Array.from({ length: 6 }, (_, i) => ({ id: `a${i}`, x1: 0, y1: i * 6, x2: 600, y2: 30 + i * 6 })),
    { id: 'rev', x1: 600, y1: 45, x2: 0, y2: 15 },
    { id: 'across', x1: 300, y1: -300, x2: 300, y2: 300 },
    { id: 'loop', x1: 50, y1: 50, x2: 50, y2: 50 },
  ]
  const b = bundleEdges(edges)!

  it('pulls compatible edges together, also when drawn the other way, and leaves crossing edges alone', () => {
    const ys = ['a0', 'a1', 'a2', 'a3', 'a4', 'a5', 'rev'].map((id) => mid(b.get(id)!)[1])
    expect(Math.max(...ys) - Math.min(...ys)).toBeLessThan(2)           // were 30 px apart
    const across = mid(b.get('across')!)
    expect(across[0]).toBeCloseTo(300, 0); expect(across[1]).toBeCloseTo(0, 0)
  })

  it('keeps every edge on its nodes, and self-loops in place', () => {
    for (const e of edges) {
      const p = b.get(e.id)!, n = p.length / 2
      expect([p[0], p[1], p[2 * n - 2], p[2 * n - 1]]).toEqual([e.x1, e.y1, e.x2, e.y2])
    }
    expect([...b.get('loop')!].every((v) => v === 50)).toBe(true)
  })

  it('blends from straight (0) to fully bundled (1) without moving the ends', () => {
    const p = b.get('a0')!, n = p.length / 2
    const straight = blendPath(p, 0)
    for (let s = 0; s < n; s++) expect(straight[2 * s + 1]).toBeCloseTo((30 * s) / (n - 1), 6)   // on the line from (0,0) to (600,30)
    expect([...blendPath(p, 1)]).toEqual([...p])
    const half = blendPath(p, 0.5)
    expect(mid(half)[1]).toBeCloseTo((mid(straight)[1] + mid(p)[1]) / 2, 6)
  })

  it('does not bundle networks above the limit (they are drawn as they are)', () => {
    const many = Array.from({ length: MAX_BUNDLE_EDGES + 1 }, (_, i) => ({ id: i, x1: 0, y1: i, x2: 10, y2: i }))
    expect(bundleEdges(many)).toBeNull()
    expect(bundleEdges(many.slice(0, 3))?.size).toBe(3)
  })

  it('writes a smooth SVG path from source to target', () => {
    expect(pathData(Float64Array.of(0, 0, 10, 0))).toBe('M0,0 L10,0')
    expect(pathData(Float64Array.of(0, 0, 5, 5, 10, 0))).toBe('M0,0 Q5,5 7.5,2.5 L10,0')
  })
})
