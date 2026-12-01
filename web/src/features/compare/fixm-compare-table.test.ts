import { describe, expect, it, vi } from 'vitest'
import { toCsv } from '../../lib/format'

// Plotly needs a browser; these tests only use the data helpers.
vi.mock('../../components/charts', () => ({ Plot: () => null, NetworkGraph: () => null }))
const { toTsv } = await import('./CompareTable')

// M80: Copy turned every comma inside a cell (gene lists, term names) into a tab.
describe('comparison table copy', () => {
  const cols = [{ key: 'term', label: 'term' }, { key: 'shared_gene_list', label: 'shared_gene_list' }, { key: 'combined_p', label: 'combined_p' }]
  const rows = [{ term: 'regulation of transcription, DNA-templated', shared_gene_list: 'TP53, MDM2, CDKN1A', combined_p: 1e-8 }]
  it('keeps commas inside cells and one tab between columns', () => {
    const lines = toTsv(rows, cols).trimEnd().split('\n')
    expect(lines[0]).toBe('term\tshared_gene_list\tcombined_p')
    expect(lines[1].split('\t')).toEqual(['regulation of transcription, DNA-templated', 'TP53, MDM2, CDKN1A', '1e-8'])
  })
  it('differs from the old comma-to-tab copy', () => {
    expect(toTsv(rows, cols)).not.toBe(toCsv(rows, cols).replace(/,/g, '\t'))
  })
  it('turns tabs and line breaks in a cell into spaces', () => {
    expect(toTsv([{ term: 'a\tb\nc', shared_gene_list: '', combined_p: '' }], cols).split('\n')[1]).toBe('a b c\t\t')
  })
})
