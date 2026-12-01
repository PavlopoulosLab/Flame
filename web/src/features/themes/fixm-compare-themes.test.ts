import { describe, expect, it, vi } from 'vitest'

// Plotly needs a browser; these tests only use the data helpers.
vi.mock('../../components/charts', () => ({ Plot: () => null, NetworkGraph: () => null }))
const { wordTermIds } = await import('./Themes')

// M81: clicking a cloud word selected every term whose name contained it as a substring,
// also terms the cloud was not built from (other sources, filtered out).
describe('word cloud selection', () => {
  const terms = [
    { id: 'GO:1', name: 'ion transport' },
    { id: 'GO:2', name: 'regulation of transcription' },
    { id: 'GO:3', name: 'Ion channel activity' },
    { id: 'GO:4', name: 'sodium ion transport' },
    { id: 'KEGG:5', name: 'ion homeostasis' },
    { id: 'GO:6', name: 'T-cell receptor (TCR) signalling' },
  ]
  const themes = [{ terms: ['GO:1', 'GO:2', 'GO:3'] }, { terms: ['GO:4', 'GO:6'] }]
  it('matches whole words only', () => {
    expect(wordTermIds('ion', terms, themes)).toEqual(['GO:1', 'GO:3', 'GO:4'])
  })
  it('leaves out terms the cloud was not built from', () => {
    expect(wordTermIds('ion', terms, themes)).not.toContain('KEGG:5')
    expect(wordTermIds('homeostasis', terms, themes)).toEqual([])
  })
  it('splits names like the server (hyphens kept inside words, brackets dropped)', () => {
    expect(wordTermIds('t-cell', terms, themes)).toEqual(['GO:6'])
    expect(wordTermIds('tcr', terms, themes)).toEqual(['GO:6'])
  })
})
