import { describe, expect, it, vi } from 'vitest'

// Plotly needs a browser; these tests only use the data helpers.
vi.mock('../../components/charts', () => ({ Plot: () => null, NetworkGraph: () => null }))
const { activePair } = await import('./Statistics')

// L77: the concordance pair kept a run that was switched off in the Runs filter.
describe('concordance pair (L77)', () => {
  it('keeps the picked pair while both runs are active', () => {
    expect(activePair(['b', 'c'], ['a', 'b', 'c'])).toEqual(['b', 'c'])
  })
  it('falls back to the first two active runs when a run of the pair is switched off', () => {
    expect(activePair(['a', 'c'], ['a', 'b'])).toEqual(['a', 'b'])
    expect(activePair(['x', 'y'], ['a', 'b', 'c'])).toEqual(['a', 'b'])
  })
  it('has no pair with fewer than two runs', () => {
    expect(activePair(['a', 'b'], ['a'])).toBeNull()
    expect(activePair(null, [])).toBeNull()
    expect(activePair(null, ['a', 'b'])).toEqual(['a', 'b'])
  })
})
