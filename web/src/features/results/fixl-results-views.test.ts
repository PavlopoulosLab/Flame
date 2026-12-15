import { createElement } from 'react'
import { renderToStaticMarkup } from 'react-dom/server'
import { afterEach, beforeEach, describe, expect, it, vi } from 'vitest'
import type { AppConfig, GseaPlotData, GseaPlotTerm, Term, ViewData } from '../../api/types'
import type { ViewProps, ViewSettings } from './views'

// Hooks run without a browser: state is the initial value, and useMemo / useCallback keep their value
// between renders while their deps are equal, as React does.
const hooks = vi.hoisted(() => ({ slot: 0, cache: [] as { deps: unknown[]; v: unknown }[] }))
vi.mock('react', async (orig) => {
  const R = await orig<typeof import('react')>()
  const memo = <T,>(fn: () => T, deps: unknown[]): T => {
    const i = hooks.slot++, c = hooks.cache[i]
    if (c && c.deps.length === deps.length && c.deps.every((d, k) => Object.is(d, deps[k]))) return c.v as T
    const v = fn(); hooks.cache[i] = { deps, v }; return v
  }
  const useMemo = memo
  const useCallback = <T,>(fn: T, deps: unknown[]) => memo(() => fn, deps)
  const useState = <T,>(init: T | (() => T)) => [typeof init === 'function' ? (init as () => T)() : init, () => {}]
  return { ...R, default: { ...R, useMemo, useCallback, useState }, useMemo, useCallback, useState }
})
// Plotly needs a browser: the Plot stub records what each view passes to it.
const plots = vi.hoisted(() => [] as Record<string, unknown>[])
vi.mock('../../components/charts', () => ({ Plot: (p: Record<string, unknown>) => { plots.push(p); return null }, NetworkGraph: () => null }))
const pal = vi.hoisted(() => ({ mode: 'flame' }))
vi.mock('../../lib/palette', async (orig) => ({ ...(await orig<typeof import('../../lib/palette')>()), usePaletteMode: () => pal.mode }))
const net = vi.hoisted(() => ({ api: (() => Promise.reject(new Error('down'))) as (...a: unknown[]) => Promise<unknown>, gsea: null as unknown }))
vi.mock('../../api/client', async (orig) => ({ ...(await orig<typeof import('../../api/client')>()), api: (...a: unknown[]) => net.api(...a), getWorkspaceId: () => 'ws' }))
vi.mock('@tanstack/react-query', () => ({ useQuery: () => ({ data: net.gsea, error: null }) }))

const views = await import('./views')
const { GseaPlots } = await import('./GseaPlot')
const { categoricalColor } = await import('../../lib/palette')

const term = (id: string, name: string, extra: Partial<Term> = {}): Term => ({
  id, source: 'GO:BP', name, pvalue: 0.01, log10p: 2, termSize: 10, querySize: 5, intersection: 2, geneRatio: 0.4, coverage: 20,
  foldEnrichment: 2, genes: 'A,B', link: 'https://www.kegg.jp/entry/hsa04110', ...extra,
})
const config = { datasourceColors: { 'GO:BP': '#ff0000', KEGG: '#00ff00' } } as unknown as AppConfig
const props = (data: ViewData, settings: ViewSettings = {}, selected = new Set<string>()): ViewProps =>
  ({ data, config, settings, selected, onSelect: () => {}, exportName: 'x' }) as unknown as ViewProps
const render = (c: unknown, p: unknown) => { hooks.slot = 0; plots.length = 0; renderToStaticMarkup(createElement(c as never, p as never)); return plots[plots.length - 1] }

beforeEach(() => {
  hooks.cache = []; pal.mode = 'flame'
  vi.stubGlobal('document', { documentElement: {} })
  vi.stubGlobal('getComputedStyle', () => ({ getPropertyValue: () => '' }))
})
afterEach(() => { vi.unstubAllGlobals() })

// L41: a palette change must recolour the scatter plot, not return the cached traces.
describe('scatter plot colours', () => {
  it('follows the palette', () => {
    const data = { view: 'scatter', availableSources: ['GO:BP', 'KEGG'], terms: [term('GO:1', 'a'), term('hsa1', 'b', { source: 'KEGG' })] } as unknown as ViewData
    const p = props(data)
    const colours = () => (render(views.ScatterView, p).data as { marker: { color: string } }[]).map((t) => t.marker.color)
    expect(colours()).toEqual(['#ff0000', '#00ff00'])
    pal.mode = 'cb'
    expect(colours()).toEqual(['GO:BP', 'KEGG'].map((s) => categoricalColor('cb', s, ['GO:BP', 'KEGG'], '#9ca3af')))
    expect(colours()).not.toEqual(['#ff0000', '#00ff00'])
  })
})

// L42: with genes as rows, the height must allow a row per gene, not per term.
describe('term-gene heatmap height', () => {
  const terms = Array.from({ length: 20 }, (_, i) => term(`GO:${i}`, `t${i}`))
  const cells = Array.from({ length: 250 }, (_, g) => ({ term: `GO:${g % 20}`, gene: `G${g}` }))
  const data = { view: 'heatmap-tg', terms, cells, availableSources: ['GO:BP'] } as unknown as ViewData
  it('counts gene rows with Rows: Genes', () => {
    expect(render(views.HeatmapView, props(data, { orientation: 'genes-rows' })).height).toBe(18 * 250 + 160)
  })
  it('still counts term rows with Rows: Terms', () => {
    expect(render(views.HeatmapView, props(data, { orientation: 'terms-rows' })).height).toBe(Math.max(420, 18 * 20 + 160))
  })
})

// L111: Magma is the real Magma map (stops from R's viridisLite::magma(9)), not Plotly's 'Hot', which ends in white.
const MAGMA9 = ['#000004', '#1D1147', '#51127C', '#822681', '#B63679', '#E65164', '#FB8861', '#FEC287', '#FCFDBF']
describe('Magma significance colours', () => {
  const data = { view: 'dotplot', availableSources: ['GO:BP'], terms: [term('GO:1', 'a', { log10p: 2 }), term('GO:2', 'b', { log10p: 9 })] } as unknown as ViewData
  const check = (scale: unknown) => {
    expect(Array.isArray(scale)).toBe(true)
    const s = scale as [number, string][]
    expect(s.map(([, c]) => c.toUpperCase())).toEqual(MAGMA9)
    expect(s.map(([v]) => v)).toEqual(MAGMA9.map((_, i) => i / 8))
    expect(s[s.length - 1][1].toLowerCase()).not.toBe('#ffffff')
  }
  it('dot plot', () => {
    const tr = (render(views.DotplotView, props(data, { palette: 'Magma' })).data as { marker: { colorscale: unknown; reversescale: boolean } }[])[0]
    check(tr.marker.colorscale)
    expect(tr.marker.reversescale).toBe(false)
  })
  it('bar chart shaded by significance', () => {
    const tr = (render(views.BarchartView, props(data, { barColors: 'Magma' })).data as { marker: { colorscale: unknown } }[])[0]
    check(tr.marker.colorscale)
  })
})

// L112: the up/down symbol key is part of the hand-drawn legend, so "Include the legend" off removes it.
describe('up & down dot plot legend', () => {
  it('names the symbol key like the other legend items', () => {
    const data = { view: 'dotplot', availableSources: ['GO:BP'], terms: [
      term('GO:1', 'a', { section: 'up', direction: 'up' }), term('GO:2', 'b', { section: 'down', direction: 'down' })] } as unknown as ViewData
    const anns = (render(views.DotplotView, props(data)).layout as { annotations: { name: string; text: string }[] }).annotations
    const key = anns.find((a) => /up.*down/.test(a.text))!
    expect(key).toBeTruthy()
    // exportFigure (components/charts.tsx) drops shapes and annotations whose name starts with "legend".
    expect(key.name.startsWith('legend')).toBe(true)
  })
})

// L35: the fallback link must not keep window.opener pointing at Flame.
describe('KEGG map link fallback', () => {
  it('clears the opener before loading the term link', async () => {
    const win = { opener: {} as unknown, location: { href: '' }, close: vi.fn() }
    vi.stubGlobal('window', { open: vi.fn(() => win) })
    {
      net.api = () => Promise.reject(new Error('rate limited'))
      const t = term('hsa04110', 'Cell cycle', { source: 'KEGG' })
      const a = views.KeggMapLink({ runId: 'r1', term: t }) as unknown as { props: { onClick: (e: unknown) => void } }
      a.props.onClick({ preventDefault: () => {}, stopPropagation: () => {} })
      await new Promise((r) => setTimeout(r, 0))
      expect(win.location.href).toBe(t.link)
      expect(win.opener).toBeNull()
    }
  })
})

// Compare: a KEGG term opens the map with the genes of every compared run, coloured by run.
describe('KEGG map link in a comparison', () => {
  it('asks the comparison for its links and opens the map coloured by run', async () => {
    const win = { opener: {} as unknown, location: { href: '' }, close: vi.fn() }
    vi.stubGlobal('window', { open: vi.fn(() => win) })
    const calls: unknown[][] = []
    net.api = (...a: unknown[]) => { calls.push(a); return Promise.resolve({ notes: [], links: [
      { label: 'KEGG map: the 2 genes of g:Profiler (1)', url: 'https://www.kegg.jp/run1', group: 'KEGG map of each run' },
      { label: 'KEGG map with the genes of the 2 runs, coloured by run', url: 'https://www.kegg.jp/both', group: 'Pathway maps' }] }) }
    const t = { id: 'map04110', source: 'KEGG', name: 'Cell cycle' }
    const a = views.KeggMapLink({ from: { runIds: ['r1', 'r2'], runs: ['r1', 'r2'] }, term: t, badgeOnly: true }) as unknown as { props: { onClick: (e: unknown) => void } }
    a.props.onClick({ preventDefault: () => {}, stopPropagation: () => {} })
    await new Promise((r) => setTimeout(r, 0))
    expect(calls[0]).toEqual(['/comparisons/pathway-links', { body: { runIds: ['r1', 'r2'], runs: ['r1', 'r2'], termId: 'map04110' } }])
    expect(win.location.href).toBe('https://www.kegg.jp/both')
    expect(views.isKeggTerm(t)).toBe(true)
  })
})

// L34 and L44: GSEA plot captions and export names.
describe('GSEA plots', () => {
  const base = 'negative regulation of transcription by '
  const gt = (id: string, name: string, es: number): GseaPlotTerm => ({
    id, name, source: 'GO:BP', nes: es * 2, es, padj: 0.01, setSize: 10, x: [0, 1], y: [0, es], hits: [1], hitGenes: ['A'], peak: 1, leadingEdge: ['A'],
  })
  const terms = [gt('GO:0000122', `${base}RNA polymerase II`, 0.5), gt('GO:0045892', `${base}competitive promoter binding`, -0.5)]
  const run = () => {
    net.gsea = { n: 100, scoreType: 'std', metric: { x: [0, 1], y: [1, -1] }, zeroCross: null, terms } as GseaPlotData
    plots.length = 0
    const html = renderToStaticMarkup(createElement(GseaPlots, { runId: 'r1', terms: [], chosen: terms.map((t) => term(t.id, t.name)), exportName: 'flame' }))
    return { html, names: plots.map((p) => p.exportName as string) }
  }
  it('gives plots whose names share a 40-character prefix their own export names', () => {
    const { names } = run()
    expect(names).toHaveLength(2)
    expect(new Set(names).size).toBe(2)
  })
  it('says the leading edge is after the peak for a negative ES', () => {
    const { html } = run()
    const caps = [...html.matchAll(/<summary[^>]*>(.*?)<\/summary>/g)].map((m) => m[1])
    expect(caps[0]).toContain('the genes before the peak')
    expect(caps[1]).toContain('the genes after the peak')
  })
})
