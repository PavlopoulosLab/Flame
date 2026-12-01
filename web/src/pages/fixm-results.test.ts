import { describe, expect, it, vi } from 'vitest'
import type { Run, Term } from '../api/types'

// Plotly needs a browser; these tests only use the data helpers.
vi.mock('../components/charts', () => ({ Plot: () => null, NetworkGraph: () => null }))
const api = vi.fn((path: string) => Promise.resolve({ path }))
vi.mock('../api/client', () => ({ api: (p: string) => api(p), getWorkspaceId: () => 'ws1', saveText: () => undefined }))

const { geneScores, pairKey, pairs, runListQuery, selectionTerms, sortChoices } = await import('./Results')

const term = (id: string, o: Partial<Term> = {}): Term => ({
  id, source: 'GO:BP', name: id, pvalue: 0.01, log10p: 2, termSize: 10, querySize: 5, intersection: 2, geneRatio: 0.4, coverage: 20,
  foldEnrichment: 2, genes: 'A,B', link: null, ...o,
})

// M44: terms clicked in the other direction of the up & down figure.
describe('selection panel on an up & down page', () => {
  const own = new Map([['GO:1', term('GO:1', { pvalue: 0.01, genes: 'UP1' })], ['GO:2', term('GO:2')]])
  const partner = new Map([['GO:1', term('GO:1', { pvalue: 0.04, genes: 'DN1' })], ['GO:3', term('GO:3', { genes: 'DN3' })]])
  it('keeps a term found only in the partner run, with its direction', () => {
    const t = selectionTerms(['GO:3'], own, { index: partner, dir: 'up', both: true })
    expect(t.map((x) => [x.id, x.direction, x.genes])).toEqual([['GO:3', 'down', 'DN3']])
  })
  it('lists a term of both runs once per direction, each with its own statistics', () => {
    const t = selectionTerms(['GO:1'], own, { index: partner, dir: 'up', both: true })
    expect(t.map((x) => [x.direction, x.pvalue, x.genes])).toEqual([['up', 0.01, 'UP1'], ['down', 0.04, 'DN1']])
  })
  it('shows only this run when the figure is not shown and no partner term is added', () => {
    const t = selectionTerms(['GO:1', 'GO:2'], own, { index: partner, dir: 'up', both: false })
    expect(t.map((x) => [x.id, x.direction])).toEqual([['GO:1', undefined], ['GO:2', undefined]])
  })
  it('without a pair, drops unknown ids as before', () => {
    expect(selectionTerms(['GO:2', 'GO:9'], own, null).map((x) => x.id)).toEqual(['GO:2'])
  })
})

// M47: rankings by a metric that no term has.
describe('ranking choices', () => {
  const values = (gsea: boolean, terms?: Term[]) => sortChoices(gsea, terms).map((s) => s.value)
  it('hides |NES| on ORA runs and fold enrichment on GSEA runs', () => {
    expect(values(false, [term('a')])).not.toContain('NES')
    expect(values(true, [term('a', { foldEnrichment: null, nes: 1.5 })])).toEqual(expect.arrayContaining(['NES', '-log10Pvalue']))
    expect(values(true, [term('a', { foldEnrichment: null, nes: 1.5 })])).not.toContain('Fold Enrichment')
  })
  it('hides fold enrichment when no term has it', () => {
    expect(values(false, [term('a', { foldEnrichment: null }), term('b', { foldEnrichment: null })])).not.toContain('Fold Enrichment')
    expect(values(false, [term('a', { foldEnrichment: null }), term('b', { foldEnrichment: 3 })])).toContain('Fold Enrichment')
  })
  it('keeps fold enrichment until the terms are loaded', () => {
    expect(values(false)).toContain('Fold Enrichment')
  })
})

// M96: the partner run must match on threshold, metric and background too.
describe('up & down pairing key', () => {
  const run = (listId: string, p: Record<string, unknown> = {}): Run => ({
    id: listId, tool: 'g:Profiler', toolKey: 'gprofiler', displayNumber: 1, paradigm: 'ORA', title: 't', listId, listName: listId,
    backgroundList: null, organismTaxId: 9606, organismName: 'Homo sapiens', status: 'complete', error: null, resultCount: 5, messages: [],
    created: 0, finished: 0,
    params: { geneListName: listId, datasources: ['GO:MF', 'GO:BP'], threshold: 0.05, namespace: 'Default namespace', metric: 'fdr', backgroundMode: 'genome', ...p } as Run['params'],
  })
  it('pairs runs that differ only in the list', () => {
    expect(pairKey(run('up'))).toBe(pairKey(run('down', { datasources: ['GO:BP', 'GO:MF'], geneListName: 'down' })))
  })
  it('does not pair runs with another threshold, metric or background', () => {
    expect(pairKey(run('up'))).not.toBe(pairKey(run('down', { threshold: 0.01 })))
    expect(pairKey(run('up'))).not.toBe(pairKey(run('down', { metric: 'bonferroni' })))
    expect(pairKey(run('up'))).not.toBe(pairKey(run('down', { backgroundMode: 'custom', backgroundList: 'expressed' })))
  })
  it('treats "Default namespace" as any namespace, as the server does', () => {
    // A finished up run stores the namespace it resolved; the down run is still running.
    expect(pairs(run('down', { namespace: 'Default namespace' }), run('up', { namespace: 'ENSG' }))).toBe(true)
    expect(pairs(run('down', { namespace: 'ENSG' }), run('up', { namespace: 'ENSG' }))).toBe(true)
    expect(pairs(run('down', { namespace: 'ENTREZGENE' }), run('up', { namespace: 'ENSG' }))).toBe(false)
    expect(pairs(run('down', { namespace: 'Default namespace', threshold: 0.01 }), run('up', { namespace: 'ENSG' }))).toBe(false)
  })
})

// M54: the gene ranking reads the run's own list by id, not whatever list now has its name.
describe('gene ranking list', () => {
  it('fetches the list by the run list id', async () => {
    const q = runListQuery('list_42')
    expect(q.queryKey).toEqual(['list-for-genes', 'ws1', 'list_42'])
    await q.queryFn()
    expect(api).toHaveBeenCalledWith('/lists/list_42')
  })
})

// Gene ranking on an up & down page: genes of the other direction keep their score from the partner list.
describe('gene scores', () => {
  it('takes scores from both lists, own first, and positions from the own list only', () => {
    const { pos, sc } = geneScores({ ids: ['tp53', 'MYC'], scores: [2.5, 1.2] }, { ids: ['EGFR', 'TP53'], scores: [-3, -9] })
    expect(sc.get('TP53')).toBe(2.5)
    expect(sc.get('EGFR')).toBe(-3)
    expect(pos.get('MYC')).toBe(2)
    expect(pos.has('EGFR')).toBe(false)
  })
  it('works without a partner list', () => {
    const { sc } = geneScores({ ids: ['A'], scores: [1] })
    expect([...sc]).toEqual([['A', 1]])
  })
})
