import { describe, expect, it, vi } from 'vitest'

// Plotly needs a browser; these tests only use the data helpers.
vi.mock('../components/charts', () => ({ Plot: () => null, NetworkGraph: () => null }))
vi.mock('../api/client', () => ({ api: () => Promise.resolve(null), getWorkspaceId: () => 'ws1', saveText: () => undefined, API_BASE: '' }))
const { toggleSource } = await import('./Compare')
const { ruleText } = await import('../features/compare/TopTerms')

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

// L75: the default is a strict majority; it is now counted on the server, out of the runs that searched the term's source.
describe('rule of the Top terms view', () => {
  it('says how the terms were chosen', () => {
    expect(ruleText({ majority: true, minAgreement: 5 }, 8)).toContain('a majority (at least two)')
    expect(ruleText({ minAgreement: 3 }, 8)).toBe('at least 3 of 8 tools')
  })
})
