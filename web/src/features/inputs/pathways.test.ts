import { describe, expect, it, vi } from 'vitest'

// Pure helpers of PathwayInput. The UI pieces it imports are replaced so no DOM or chart code loads.
vi.mock('../../api/client', () => ({ api: vi.fn() }))
vi.mock('../../components/ui', () => ({ BusyBar: () => null, ErrorNote: () => null, Field: () => null, Modal: () => null, Note: () => null, OrganismPicker: () => null }))
vi.mock('./FetchInput', () => ({ GenePicker: () => null }))

import { effectiveTaxid, genesBody, hitLink, isGoId, searchBody, sizeLabel, toHits, toModels } from './PathwayInput'

describe('toHits', () => {
  it('cleans hits: unique ids, names fall back to ids, sizes only when numbers', () => {
    const hits = toHits({ hits: [
      { id: 'R-HSA-109581', name: 'Apoptosis', detail: 'Homo sapiens', size: 180, species: 'Homo sapiens' },
      { id: 'R-HSA-109581', name: 'duplicate' },
      { id: 'R-HSA-1', name: '', detail: null, size: null },
      { id: '', name: 'no id' },
      { name: 'missing id' },
    ] })
    expect(hits).toEqual([
      { id: 'R-HSA-109581', name: 'Apoptosis', detail: 'Homo sapiens', size: 180, species: 'Homo sapiens' },
      { id: 'R-HSA-1', name: 'R-HSA-1', detail: '', size: undefined, species: undefined },
    ])
  })
  it('accepts a single unboxed hit, an empty answer and null', () => {
    expect(toHits({ hits: { id: 'GO:0006915', name: 'apoptotic process', detail: 'biological process' } })).toHaveLength(1)
    expect(toHits({ hits: [] })).toEqual([])
    expect(toHits(null)).toEqual([])
    expect(toHits({})).toEqual([])
  })
})

describe('toModels', () => {
  it('keeps unique models with ids, naming untitled ones by id', () => {
    expect(toModels({ models: [{ id: 'gomodel:1', name: ' A ' }, { id: 'gomodel:1', name: 'dup' }, { id: 'gomodel:2', name: null }, { name: 'x' }] }))
      .toEqual([{ id: 'gomodel:1', name: 'A' }, { id: 'gomodel:2', name: 'gomodel:2' }])
    expect(toModels({ models: { id: 'gomodel:3', name: 'one' } })).toEqual([{ id: 'gomodel:3', name: 'one' }])
    expect(toModels(null)).toEqual([])
  })
})

describe('request bodies', () => {
  it('searches NDEx as human whatever organism is set', () => {
    expect(searchBody('ndex', '  cell cycle ', 10090)).toEqual({ database: 'ndex', query: 'cell cycle', organismTaxId: 9606 })
    expect(searchBody('reactome', 'apoptosis', 10090)).toEqual({ database: 'reactome', query: 'apoptosis', organismTaxId: 10090 })
    expect(effectiveTaxid('go', 7227)).toBe(7227)
  })
  it('sends GO options only for GO terms', () => {
    const go = { evidence: 'manual' as const, children: false }
    expect(genesBody('go', 'GO:0006915', 9606, go)).toEqual({ database: 'go', id: 'GO:0006915', organismTaxId: 9606, params: { evidence: 'manual', children: false } })
    expect(genesBody('reactome', 'R-HSA-109581', 10090, go).params).toEqual({})
    expect(genesBody('ndex', 'abc', 10090, go).organismTaxId).toBe(9606)
    expect(genesBody('gocam', 'gomodel:1', 10090, go)).toEqual({ database: 'gocam', id: 'gomodel:1', organismTaxId: 10090, params: {} })
  })
})

describe('links and labels', () => {
  it('links hits to their source page', () => {
    expect(hitLink('reactome', 'R-HSA-109581')).toBe('https://reactome.org/content/detail/R-HSA-109581')
    expect(hitLink('ndex', 'a-b')).toBe('https://www.ndexbio.org/viewer/networks/a-b')
    expect(hitLink('go', 'GO:0006915')).toBe('https://www.ebi.ac.uk/QuickGO/term/GO:0006915')
    expect(hitLink('ndex', 'a b/c')).toBe('https://www.ndexbio.org/viewer/networks/a%20b%2Fc')
  })
  it('recognises GO ids and names the size column', () => {
    expect(isGoId('GO:0006915')).toBe(true)
    expect(isGoId('GO:12')).toBe(false)
    expect(isGoId('R-HSA-1')).toBe(false)
    expect(sizeLabel('ndex')).toBe('Nodes')
  })
})
