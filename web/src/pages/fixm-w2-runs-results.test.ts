import { describe, expect, it, vi } from 'vitest'
import type { GeneScores, Term, ViewData } from '../api/types'

const api = vi.fn(async (_p: string) => ({}))
vi.mock('../api/client', () => ({ api: (p: string) => api(p), getWorkspaceId: () => 'ws1', saveText: () => undefined }))
// Plotly needs a browser; these tests only use the data helpers.
vi.mock('../components/charts', () => ({ Plot: () => null, NetworkGraph: () => null }))

const { fromGeneScores, geneScores, runGeneScoresQuery } = await import('./Results')
const { networkSelection } = await import('../features/results/views')

const term = (id: string, genes: string): Term => ({
  id, source: 'GO:BP', name: id, pvalue: 0.01, log10p: 2, termSize: 10, querySize: 5, intersection: 2, geneRatio: 0.4, coverage: 20,
  foldEnrichment: 2, genes, link: null,
})

// M54: scores and positions come from the run, keyed by the term genes (symbols), not by the list IDs.
describe('gene scores of a run', () => {
  it('asks the run for its gene scores', async () => {
    const q = runGeneScoresQuery('gprofiler_3')
    expect(q.queryKey).toEqual(['gene-scores', 'ws1', 'gprofiler_3'])
    await q.queryFn()
    expect(api).toHaveBeenCalledWith('/runs/gprofiler_3/gene-scores')
  })
  it('keys positions and scores by the returned gene, with the list position from the server', () => {
    const own: GeneScores = { ranked: true, listChanged: false, genes: [
      { gene: 'TP53', input: 'ENSG00000141510', position: 7, score: 2.5 },
      { gene: 'myc', input: 'ENSG00000136997', position: null, score: null },
    ] }
    const partner: GeneScores = { ranked: true, listChanged: false, genes: [{ gene: 'EGFR', input: 'ENSG00000146648', position: 1, score: -3 }] }
    const { pos, sc } = geneScores(fromGeneScores(own), fromGeneScores(partner))
    expect(pos.get('TP53')).toBe(7)
    expect(sc.get('TP53')).toBe(2.5)
    expect(pos.has('MYC')).toBe(false)
    expect(sc.has('MYC')).toBe(false)
    // The other direction keeps its score, not its position.
    expect(sc.get('EGFR')).toBe(-3)
    expect(pos.has('EGFR')).toBe(false)
  })
  it('gives nothing while the scores are loading', () => {
    const { pos, sc } = geneScores(fromGeneScores(undefined))
    expect(pos.size + sc.size).toBe(0)
  })
})

// M52: a gene node named like a term has the id "gene:<symbol>"; selecting it selects the terms with that gene.
describe('network selection', () => {
  const data = {
    view: 'network-tg',
    terms: [term('STAT3', 'STAT3,JAK1'), term('GO:2', 'JAK1')],
    network: { layout: 'force', edges: [], nodes: [
      { id: 'STAT3', label: 'STAT3', kind: 'term', group: 'Custom', name: 'STAT3 targets', x: 0, y: 0 },
      { id: 'gene:STAT3', label: 'STAT3', kind: 'gene', group: 'Gene', name: 'STAT3', x: 0, y: 0 },
      { id: 'JAK1', label: 'JAK1', kind: 'gene', group: 'Gene', name: 'JAK1', x: 0, y: 0 },
    ] },
  } as unknown as ViewData
  it('maps a prefixed gene node to its symbol', () => {
    expect(networkSelection(data, ['gene:STAT3'])).toEqual(['STAT3'])
  })
  it('keeps term nodes and plain gene nodes as before', () => {
    expect(networkSelection(data, ['STAT3'])).toEqual(['STAT3'])
    expect(networkSelection(data, ['JAK1'])).toEqual(['STAT3', 'GO:2'])
  })
})
