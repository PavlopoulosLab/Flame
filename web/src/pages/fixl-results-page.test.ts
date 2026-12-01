import { afterEach, describe, expect, it, vi } from 'vitest'
import type { Term, ViewData } from '../api/types'

// Plotly needs a browser; these tests only use the helpers of the results page.
vi.mock('../components/charts', () => ({ Plot: () => null, NetworkGraph: () => null }))
const api = vi.fn((path: string, o?: unknown) => Promise.resolve({ path, o }))
const saveText = vi.fn()
vi.mock('../api/client', () => ({ api: (p: string, o?: unknown) => api(p, o), getWorkspaceId: () => 'ws1', saveText: (...a: unknown[]) => saveText(...a) }))

const R = await import('./Results')

const term = (id: string, o: Partial<Term> = {}): Term => ({
  id, source: 'GO:BP', name: id, pvalue: 0.01, log10p: 2, termSize: 10, querySize: 5, intersection: 2, geneRatio: 0.4, coverage: 20,
  foldEnrichment: 2, genes: 'A,B', link: null, ...o,
})
const view = (o: Partial<ViewData>): ViewData => ({ view: 'dotplot', totalCount: 50, filteredCount: 30, shownCount: 20, availableSources: [], terms: [], ...o })

afterEach(() => { vi.unstubAllGlobals(); vi.restoreAllMocks(); saveText.mockClear() })

// L31: "Shown terms" exports hold the terms drawn.
describe('shown terms of split and up & down plots', () => {
  it('collects each source\'s own top terms in split mode', async () => {
    const per = { 'GO:BP': [term('b1'), term('b2')], KEGG: [term('k1')] } as Record<string, Term[]>
    const got = await R.shownTermsFor([term('b1')], ['GO:BP', 'KEGG'], (src) => Promise.resolve(view({ terms: per[src] })), null)
    expect(got.map((t) => t.id)).toEqual(['b1', 'b2', 'k1'])
  })
  it('the split query asks for one source and shares the plot\'s cache key', async () => {
    const q = R.sourceViewQuery('r1', 'heatmap-tg', 'sankey', { search: 'x' }, 'KEGG', 20, 'Gene Ratio', { layout: 'force' }, null)
    expect(q.queryKey).toEqual(['view', 'ws1', 'r1', 'sankey', { search: 'x', sources: ['KEGG'] }, 20, 'Gene Ratio', null])
    await q.queryFn()
    expect(api).toHaveBeenLastCalledWith('/runs/r1/view', { body: { view: 'heatmap-tg', filters: { search: 'x', sources: ['KEGG'] }, top: 20, sortBy: 'Gene Ratio', settings: { layout: 'force' } } })
  })
  it('gives both directions on an up & down page, the view\'s terms otherwise', async () => {
    const both = R.upDownTerms({ up: [term('u')], down: [term('d')] }, null).terms
    expect((await R.shownTermsFor([term('u')], null, () => Promise.reject(new Error('no')), both)).map((t) => [t.id, t.direction])).toEqual([['u', 'up'], ['d', 'down']])
    expect((await R.shownTermsFor([term('u')], null, () => Promise.reject(new Error('no')), null)).map((t) => t.id)).toEqual(['u'])
  })
  it('one figure: a term of both lists is listed once per direction, with each list\'s statistics', () => {
    const top = { up: [term('s', { pvalue: 0.01 }), term('u')], down: [term('d')] }
    const full = { up: [term('s', { pvalue: 0.01 }), term('u')], down: [term('d'), term('s', { pvalue: 0.04 })] }
    const { terms, shared } = R.upDownTerms(top, full)
    expect(shared).toEqual(['s'])
    expect(terms.map((t) => [t.id, t.direction, t.section, t.pvalue])).toEqual([
      ['u', 'up', 'up', 0.01], ['d', 'down', 'down', 0.01], ['s', 'up', 'shared', 0.01], ['s', 'down', 'shared', 0.04]])
  })
})

// L32: Print / PDF must not also download the table.
describe('print of the selection', () => {
  const setup = (opened: unknown) => {
    const open = vi.fn(() => opened)
    vi.stubGlobal('window', { open })
    vi.spyOn(URL, 'createObjectURL').mockReturnValue('blob:x')
    vi.spyOn(URL, 'revokeObjectURL').mockImplementation(() => undefined)
    return open
  }
  it('opens the table without noopener, prints it and saves no file', () => {
    const w = { opener: {}, addEventListener: vi.fn(), print: vi.fn() }
    const open = setup(w)
    R.printHtml('<table></table>', 'x_selection.html')
    expect(open).toHaveBeenCalledWith('blob:x', '_blank')
    expect(saveText).not.toHaveBeenCalled()
    expect(w.opener).toBeNull()
    expect(w.addEventListener).toHaveBeenCalledWith('load', expect.any(Function))
  })
  it('saves the file when the pop-up is blocked', () => {
    setup(null)
    R.printHtml('<table></table>', 'x_selection.html')
    expect(saveText).toHaveBeenCalledWith('<table></table>', 'x_selection.html', 'text/html')
  })
})

// L33: captions count the representative terms after redundancy reduction.
describe('top X of Y captions', () => {
  it('says "all" when every representative term is shown', () => {
    expect(R.poolCaption(view({ filteredCount: 30, shownCount: 12, reduction: { before: 30, after: 12, cutoff: 0.5 } }))).toBe('all 12 representative')
  })
  it('counts the pool after reduction', () => {
    expect(R.poolCaption(view({ filteredCount: 30, shownCount: 20, reduction: { before: 30, after: 25, cutoff: 0.5 } }))).toBe('top 20 of 25 representative')
  })
  it('is unchanged without reduction', () => {
    expect(R.poolCaption(view({ filteredCount: 30, shownCount: 20 }))).toBe('top 20 of 30')
    expect(R.poolCaption(view({ filteredCount: 7, shownCount: 7, reduction: null }))).toBe('all 7')
  })
})

// L36: another view's data is not drawn while a new view loads.
describe('placeholder data between views', () => {
  const prev = view({ view: 'table' })
  const key = (v: string) => ({ queryKey: ['view', 'ws1', 'r1', v, {}, 20, 'x', null] as const })
  it('drops the data of another server view', () => {
    expect(R.keepSameView('network-tt')(prev, key('table'))).toBeUndefined()
    expect(R.keepSameView('chord')(prev, key('heatmap-tg'))).toBeUndefined()
    expect(R.keepSameView('table')(prev, undefined)).toBeUndefined()
  })
  it('keeps the data while filters change in the same view, or a tab drawn from it', () => {
    expect(R.keepSameView('network-tt')(prev, key('network-tt'))).toBe(prev)
    expect(R.keepSameView('themes')(prev, key('table'))).toBe(prev)
    expect(R.keepSameView('chord')(prev, key('heatmap-tt'))).toBe(prev)
  })
})

// L37: the term-term similarity is over the user's genes in each term.
describe('term-term heatmap help', () => {
  it('describes the Jaccard index of the user\'s genes', () => {
    expect(R.VIEW_HELP['heatmap-tt']).toContain('your genes found in both terms')
    expect(R.VIEW_HELP['heatmap-tt']).not.toContain('all genes of the two terms')
  })
})

// L39: a gene focus that no selected term has is ignored.
describe('gene focus of the selection', () => {
  const terms = [term('a', { genes: 'TP53,MDM2' }), term('b', { genes: 'EGFR' })]
  it('keeps a focus some selected term has, in any case', () => {
    expect(R.activeFocus('tp53', terms)).toBe('tp53')
  })
  it('drops a focus left over from an earlier selection', () => {
    expect(R.activeFocus('BRCA1', terms)).toBeNull()
    expect(R.activeFocus('TP53', [])).toBeNull()
    expect(R.activeFocus(null, terms)).toBeNull()
  })
})

// L40: GSEA defaults are derived, not stored, so a fresh page has nothing to undo.
describe('run defaults', () => {
  const user = { labels: 'name' as const, palette: 'OrRd' as const }
  it('GSEA runs plot and list NES by default', () => {
    const d = R.runDefaults(user, null, true)
    expect(d.settings).toMatchObject({ xAxis: 'nes', barMetric: 'nes' })
    expect(d.columns).toEqual(['source', 'id', 'name', 'pvalue', 'nes', 'intersection', 'coverage', 'genes'])
  })
  it('ORA runs keep the gene ratio and no NES column', () => {
    const d = R.runDefaults(user, null, false)
    expect(d.settings.xAxis).toBe('geneRatio')
    expect(d.settings.barMetric).toBeUndefined()
    expect(d.columns).not.toContain('nes')
  })
  it('the user\'s own choices win over the defaults', () => {
    const d = R.runDefaults({ ...user, xAxis: 'coverage', barMetric: 'log10p' }, ['id', 'name'], true)
    expect(d.settings).toMatchObject({ xAxis: 'coverage', barMetric: 'log10p' })
    expect(d.columns).toEqual(['id', 'name'])
  })
})

// L43: no toolbar Image export when the up & down figure is two panels.
describe('toolbar image export', () => {
  it('is hidden for up & down panels and split sources', () => {
    expect(R.offersImage('dotplot', false, true)).toBe(false)
    expect(R.offersImage('dotplot', true, false)).toBe(false)
  })
  it('is offered for one plot, never for the table', () => {
    expect(R.offersImage('dotplot', false, false)).toBe(true)
    expect(R.offersImage('table', false, false)).toBe(false)
  })
})
