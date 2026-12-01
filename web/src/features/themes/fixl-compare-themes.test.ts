import { QueryClient, QueryClientProvider } from '@tanstack/react-query'
import { createElement } from 'react'
import { renderToStaticMarkup } from 'react-dom/server'
import { describe, expect, it, vi } from 'vitest'

// Plotly needs a browser: the Plot stub records what the themes view passes to it.
const plots = vi.hoisted(() => [] as Record<string, unknown>[])
vi.mock('../../components/charts', () => ({ Plot: (p: Record<string, unknown>) => { plots.push(p); return null }, NetworkGraph: () => null }))
vi.mock('../../components/WordCloud', () => ({ WordCloud: () => null }))
const { ThemesView, cloudTitle, themeRowLabels } = await import('./Themes')

const theme = (id: string, label: string) => ({
  id, label, leadTerm: id, size: 1, bestP: 1e-5, score: 5, terms: [id], genes: ['A'], sources: { 'GO:BP': 1 }, keywords: [], cohesion: 1, runs: { r1: { terms: 1 } },
})
const render = (data: Record<string, unknown>) => {
  const qc = new QueryClient()
  const body = { runIds: ['r1'] }
  qc.setQueryData(['themes', null, '/comparisons/themes', JSON.stringify(body), 0.35], data)
  plots.length = 0
  const html = renderToStaticMarkup(createElement(QueryClientProvider, { client: qc }, createElement(ThemesView, {
    path: '/comparisons/themes', body, terms: [], onSelect: () => {}, colorOf: () => '#000', baseName: 'x' })))
  return { html, plot: plots[plots.length - 1] }
}
const result = (themes: ReturnType<typeof theme>[], termCount: number, totalTerms?: number) => ({
  themes, words: [], termCount, totalTerms, cutoff: 0.35, method: 'm', runs: [{ id: 'r1', label: 'Run 1', tool: 'gProfiler', listName: 'L' }], activeRunIds: ['r1'],
})

// L76: the server groups only the 800 most significant terms, but the heading said "all 800 terms".
describe('word cloud heading (L76)', () => {
  it('says when only the most significant terms were used', () => {
    expect(cloudTitle(800, 2300)).toBe(`Word cloud of the 800 most significant of ${(2300).toLocaleString()} terms`)
    expect(cloudTitle(120, 120)).toBe('Word cloud of all 120 terms')
    expect(cloudTitle(120)).toBe('Word cloud of all 120 terms')
  })
  it('shows the cap in the view and notes it in the themes panel', () => {
    const capped = render(result([theme('t1', 'a')], 800, 2300)).html
    expect(capped).toContain('most significant of')
    expect(capped).not.toContain('Word cloud of all')
    expect(capped).toMatch(/Only the 800 most significant of [\d,.\s]+ terms are grouped/)
    const full = render(result([theme('t1', 'a')], 120, 120)).html
    expect(full).toContain('Word cloud of all 120 terms')
    expect(full).not.toContain('are grouped')
  })
})

// L80: two themes whose labels share the first 39 characters became one heatmap row.
describe('themes-by-run heatmap rows (L80)', () => {
  const a = 'regulation of transcription by RNA polymerase II'
  const b = 'regulation of transcription by RNA polymerase III'
  it('keeps one row per theme when cut labels match', () => {
    const y = themeRowLabels([{ label: a }, { label: b }, { label: 'apoptosis' }, { label: 'apoptosis' }])
    expect(new Set(y).size).toBe(4)
    expect(y[2]).toBe('3. apoptosis')
    expect(y[0]).toBe(`1. ${a.slice(0, 36)}…`)
    expect(y.every((s) => s.length <= 41)).toBe(true)
  })
  it('passes the unique rows to the heatmap', () => {
    const { plot } = render(result([theme('t1', a), theme('t2', b)], 2, 2))
    const y = (plot.data as { y: string[] }[])[0].y
    expect(y).toHaveLength(2)
    expect(new Set(y).size).toBe(2)
  })
})
