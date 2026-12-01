import { describe, expect, it, vi } from 'vitest'
import type { Term, ViewData } from '../../api/types'
import type { ViewSettings } from './views'

// Plotly needs a browser; these tests only use the data helpers.
vi.mock('../../components/charts', () => ({ Plot: () => null, NetworkGraph: () => null }))

const { gseaPlotTerms } = await import('./GseaPlot')
const { heatmapTraces } = await import('./views')

const term = (id: string, name: string, source = 'GO:BP'): Term => ({
  id, source, name, pvalue: 0.01, log10p: 2, termSize: 10, querySize: 5, intersection: 2, geneRatio: 0.4, coverage: 20,
  foldEnrichment: 2, genes: 'A,B', link: null,
})
const settings: ViewSettings = { labels: 'name', xAxis: 'geneRatio', palette: 'OrRd', layout: 'force', similarityCutoff: 10, minShared: 3 }

// M45: a term selected in another view may lie outside this tab's top N.
describe('GSEA plot terms', () => {
  const shown = Array.from({ length: 20 }, (_, i) => term(`GO:${i}`, `t${i}`))
  it('plots the selected terms even when they are not in the shown top N', () => {
    expect(gseaPlotTerms(shown, [term('GO:99', 'high NES')]).map((t) => t.id)).toEqual(['GO:99'])
  })
  it('falls back to the first 12 shown terms when nothing is selected', () => {
    expect(gseaPlotTerms(shown, []).map((t) => t.id)).toEqual(shown.slice(0, 12).map((t) => t.id))
  })
})

// M46: terms with equal (or equally truncated) names must keep their own heatmap rows.
describe('heatmap term labels', () => {
  const long = 'positive regulation of cellular protein '
  const terms = [term('hsa04210', 'Apoptosis', 'KEGG'), term('R-HSA-109581', 'Apoptosis', 'REAC'),
    term('GO:1', `${long}metabolic process`), term('GO:2', `${long}localization`)]
  const unique = (xs: unknown) => new Set(xs as string[]).size
  it('term x gene: one row per term', () => {
    const data = { view: 'heatmap-tg', terms, cells: terms.map((t, i) => ({ term: t.id, gene: `G${i}` })) } as unknown as ViewData
    const [tr] = heatmapTraces(data, settings, 'flame') as { y: string[]; z: number[][] }[]
    expect(unique(tr.y)).toBe(4)
    expect(tr.z.map((r) => r.indexOf(1))).toEqual([0, 1, 2, 3])
  })
  it('term x term: one row and column per term', () => {
    const data = { view: 'heatmap-tt', terms, cells: [] } as unknown as ViewData
    const [tr] = heatmapTraces(data, settings, 'flame') as { x: string[]; y: string[] }[]
    expect(unique(tr.x)).toBe(4)
    expect(unique(tr.y)).toBe(4)
  })
})
