import { describe, expect, it, vi } from 'vitest'

// The modal pulls in plotly, which needs a browser; the helper under test does not.
vi.mock('plotly.js-dist-min', () => ({ default: {} }))
import { volcanoMaxY } from './InputModal'

// H21: the volcano's y-axis top must not spread every point into Math.max (stack overflow past ~125k points).
describe('volcanoMaxY', () => {
  it('handles a transcript-level table of 300,000 points', () => {
    const pts = Array.from({ length: 300_000 }, (_, i) => ({ negLog10p: (i % 1000) / 100 }))
    pts[123_456] = { negLog10p: 42 }
    expect(volcanoMaxY(pts)).toBe(42)
  })
  it('never goes below 1 and copes with an empty table', () => {
    expect(volcanoMaxY([])).toBe(1)
    expect(volcanoMaxY([{ negLog10p: 0.2 }, { negLog10p: 0.5 }])).toBe(1)
    expect(volcanoMaxY([{ negLog10p: 300 }, { negLog10p: 2 }])).toBe(300)
  })
})
