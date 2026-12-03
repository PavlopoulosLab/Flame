import { describe, expect, it, vi } from 'vitest'

// Lists saved with scores from GenePicker: genes without a value (seed genes of an interactors list)
// are left out and named, never saved with a made-up score of 0.
vi.mock('react-router-dom', () => ({ useNavigate: () => () => {} }))
vi.mock('../../api/client', () => ({ api: () => Promise.resolve(null), getWorkspaceId: () => 'ws1' }))
vi.mock('../../api/hooks', () => ({ useCreateList: () => ({}) }))
vi.mock('../../components/charts', () => ({ Plot: () => null }))
vi.mock('../../components/DbLogo', () => ({ DbLogo: () => null, DbSources: () => null }))
vi.mock('../../components/ui', () => ({ BusyBar: () => null, CopyButton: () => null, ErrorNote: () => null, Field: () => null, GeneCardsLink: () => null,
  GeneChips: () => null, Modal: () => null, Note: () => null, OrganismPicker: () => null }))
vi.mock('./InputModal', () => ({ SaveList: () => null }))
vi.mock('../../lib/xlsx', () => ({ saveXlsx: () => {} }))

const { scoredGenes, unscoredNote } = await import('./FetchInput')
type G = { gene: string; value?: number; score?: number }
const value = (g: G) => g.value ?? g.score ?? null

describe('scoredGenes', () => {
  it('leaves seed genes without a value out instead of scoring them 0', () => {
    const genes: G[] = [{ gene: 'TP53' }, { gene: 'MDM2' }, { gene: 'EP300', value: 0.999 }, { gene: 'USP7', value: 0.98 }, { gene: 'Z', value: 0 }]
    const r = scoredGenes(genes, value)
    expect(r.ids).toEqual(['EP300', 'USP7', 'Z'])
    expect(r.scores).toEqual([0.999, 0.98, 0])                     // a real 0 is kept
    expect(r.unscored).toEqual(['TP53', 'MDM2'])
    expect(r.scores).not.toContain(undefined)
  })
  it('skips values that are not finite numbers', () => {
    expect(scoredGenes([{ gene: 'A', value: Number.NaN }, { gene: 'B', score: 2 }], value)).toEqual({ ids: ['B'], scores: [2], unscored: ['A'] })
  })
})

describe('unscoredNote', () => {
  it('names the genes left out and how to keep them', () => {
    expect(unscoredNote(['TP53'])).toBe('1 gene without a value (TP53) is left out of the ranked list. Untick the box to save it too.')
    expect(unscoredNote(['A', 'B', 'C', 'D', 'E', 'F', 'G'])).toBe('7 genes without a value (A, B, C, D, E +2) are left out of the ranked list. Untick the box to save them too.')
  })
})
