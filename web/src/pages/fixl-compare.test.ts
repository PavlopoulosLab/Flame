import { describe, expect, it, vi } from 'vitest'

// Plotly needs a browser; these tests only use the data helpers.
vi.mock('../components/charts', () => ({ Plot: () => null, NetworkGraph: () => null }))
vi.mock('../api/client', () => ({ api: () => Promise.resolve(null), getWorkspaceId: () => 'ws1', saveText: () => undefined, API_BASE: '' }))
const { toggleSource, majorityOf } = await import('./Compare')

// L81: switching every Source chip off sent sources: [], which the server reads as "all sources",
// while the chips and tabs showed none.
describe('source chips (L81)', () => {
  const all = ['GO:BP', 'KEGG', 'REAC']
  it('turns sources off one at a time', () => {
    expect(toggleSource(undefined, 'KEGG', all)).toEqual(['GO:BP', 'REAC'])
    expect(toggleSource(['GO:BP', 'REAC'], 'GO:BP', all)).toEqual(['REAC'])
  })
  it('goes back to all sources when the last one is switched off', () => {
    expect(toggleSource(['REAC'], 'REAC', all)).toBeUndefined()
    expect(toggleSource(['GO:BP'], 'GO:BP', ['GO:BP'])).toBeUndefined()
  })
  it('goes back to all sources when every one is on again', () => {
    expect(toggleSource(['GO:BP', 'REAC'], 'KEGG', all)).toBeUndefined()
  })
})

// L75: the "(majority)" default was half the runs: 1 of 2, 2 of 4.
describe('majority of runs (L75)', () => {
  it('is a strict majority, as on the server', () => {
    expect([1, 2, 3, 4, 5].map(majorityOf)).toEqual([1, 2, 2, 3, 3])
  })
})
