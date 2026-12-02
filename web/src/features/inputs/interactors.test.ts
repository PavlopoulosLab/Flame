import { describe, expect, it, vi } from 'vitest'

// Pure helpers of InteractorsInput. The UI modules are stubbed so the file loads without a DOM.
vi.mock('../../api/client', () => ({ api: () => Promise.resolve(null) }))
vi.mock('../../components/ui', () => ({ BusyBar: () => null, ErrorNote: () => null, Field: () => null, Modal: () => null, Note: () => null, OrganismPicker: () => null }))
vi.mock('../../lib/xlsx', () => ({ saveXlsx: () => {} }))
vi.mock('./FetchInput', () => ({ GenePicker: () => null }))

const m = await import('./InteractorsInput')
const S = m.DEFAULT_SETTINGS
const withS = (patch: Partial<typeof S>) => ({ ...S, ...patch })

describe('splitSeeds', () => {
  it('splits on spaces, commas, semicolons and new lines and keeps the first spelling', () => {
    expect(m.splitSeeds(' TP53, EGFR;MDM2\nTP53\t\tP04637 ')).toEqual(['TP53', 'EGFR', 'MDM2', 'P04637'])
    expect(m.splitSeeds('   ')).toEqual([])
  })
})

describe('fetchProblem', () => {
  it('needs 1 to 200 genes and a database', () => {
    expect(m.fetchProblem([], S)).toMatch(/at least one gene/)
    expect(m.fetchProblem(Array.from({ length: 201 }, (_, i) => `G${i}`), S)).toMatch(/at most 200/)
    expect(m.fetchProblem(['TP53'], withS({ databases: [] }))).toMatch(/database/)
    expect(m.fetchProblem(['TP53'], S)).toBeNull()
  })
  it('needs a STRING channel when STRING is ticked', () => {
    expect(m.fetchProblem(['TP53'], withS({ string: { ...S.string, channels: [] } }))).toMatch(/channel/)
  })
  it('refuses OmniPath alone for an organism it does not cover', () => {
    expect(m.fetchProblem(['TP53'], withS({ databases: ['omnipath'], taxid: 7955 }))).toMatch(/human, mouse and rat/)
    expect(m.fetchProblem(['Trp53'], withS({ databases: ['omnipath'], taxid: 10090 }))).toBeNull()
    expect(m.fetchProblem(['tp53'], withS({ databases: ['omnipath', 'intact'], taxid: 7955 }))).toBeNull()
  })
})

describe('interactorsBody', () => {
  it('sends only the settings of the databases asked, with numbers clamped', () => {
    const b = m.interactorsBody(['TP53'], withS({
      databases: ['string', 'omnipath', 'intact'], taxid: 7955, includeSeeds: true,
      string: { ...S.string, limit: 9999 }, intact: { minScore: 2, limit: 10 },
    }))
    expect(b.databases).toEqual(['string', 'intact'])
    expect(b.organismTaxId).toBe(7955)
    expect(b.includeSeeds).toBe(true)
    expect(b.params).toEqual({
      string: { score: 0.4, networkType: 'functional', channels: S.string.channels, limit: 500 },
      intact: { minScore: 1, limit: 50 },
    })
  })
  it('keeps OmniPath settings for human', () => {
    const b = m.interactorsBody(['TP53', 'MDM2'], withS({ databases: ['omnipath'], omnipath: { datasets: ['omnipath', 'collectri'], direction: 'upstream', limit: Number.NaN } }))
    expect(b.genes).toEqual(['TP53', 'MDM2'])
    expect(b.params).toEqual({ omnipath: { datasets: ['omnipath', 'collectri'], direction: 'upstream', limit: 500 } })
  })
})

describe('normalizeResult', () => {
  it('turns bare values into arrays and drops nulls', () => {
    const r = m.normalizeResult({
      genes: { gene: 'MDM2', from: 'STRING', value: 0.999, q: null, note: 'with TP53 (0.999)' }, organismTaxId: 9606,
      interactions: { seed: 'TP53', partner: 'MDM2', database: 'string', score: 0.999 }, seedsFound: 'TP53', seedsMissing: null, note: '', link: null,
    } as never)
    expect(r.genes).toEqual([{ gene: 'MDM2', from: ['STRING'], value: 0.999, q: undefined, note: 'with TP53 (0.999)' }])
    expect(r.interactions).toHaveLength(1)
    expect(r.seedsFound).toEqual(['TP53'])
    expect(r.seedsMissing).toEqual([])
    expect(r.note).toBeUndefined()
    expect(r.link).toBeUndefined()
  })
})

describe('display text', () => {
  it('labels databases, directions and scores', () => {
    expect(m.dbLabel('omnipath')).toBe('OmniPath')
    expect(m.dbLabel('IntAct')).toBe('IntAct')
    expect(m.dbLabel('other')).toBe('other')
    expect(m.directionText({ direction: 'upstream', sign: 'activation' })).toBe('upstream · activation')
    expect(m.directionText({ direction: '', sign: '' })).toBe('')
    expect(m.scoreText(3)).toBe('3')
    expect(m.scoreText(0.91234)).toBe('0.912')
    expect(m.scoreText(null)).toBe('')
  })
  it('summarises seeds found and missing', () => {
    expect(m.seedsLine([], [])).toBe('')
    expect(m.seedsLine(['TP53', 'MDM2'], [])).toBe('Partners found for 2 of 2 genes.')
    expect(m.seedsLine(['TP53'], ['FOO'])).toBe('Partners found for 1 of 2 genes. None for FOO.')
  })
})
