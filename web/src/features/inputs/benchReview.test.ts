import { describe, expect, it, vi } from 'vitest'
import { DEFAULT_PLOT, figWidths, minFigWidth, pairShown, type PlotOpts } from './benchPlot'
import { pairActions } from './BenchPlotControls'
import { benchDetailP, benchStatNames, prismStars } from './BenchInput'
import { normalityClipboard } from './BenchNormality'
import { delimited, type Table } from './benchReports'

// The components draw with Plotly, which needs a browser: only their pure helpers are tested here.
vi.mock('plotly.js-dist-min', () => ({ default: {} }))

describe("'Only significant' hides the ns comparisons in every target", () => {
  // IL6: LPS vs Vehicle p = 0.001; TNF: the same pair, p = 0.4. The picker merges the pair (stars of the smallest p).
  const il6 = { a: 'LPS', b: 'Vehicle', stars: '**' }, tnf = { a: 'LPS', b: 'Vehicle', stars: 'ns' }
  it('hides the ns bracket of TNF but keeps the star of IL6', () => {
    const o = pairActions.significant({ ...DEFAULT_PLOT })
    expect(o.hideNs).toBe(true)
    expect(o.hiddenPairs).toEqual([])
    expect(pairShown(o, il6)).toBe(true)
    expect(pairShown(o, tnf)).toBe(false)
  })
  it('ticking one pair keeps Hide ns on; All turns it off', () => {
    let o: PlotOpts = pairActions.significant({ ...DEFAULT_PLOT })
    o = pairActions.toggle(o, 'A vs Vehicle', false)
    expect(o.hideNs).toBe(true)
    expect(o.hiddenPairs).toEqual(['A vs Vehicle'])
    o = pairActions.toggle(o, 'A vs Vehicle', true)
    expect(o.hiddenPairs).toEqual([])
    expect(o.hideNs).toBe(true)
    o = pairActions.all(o)
    expect(o.hideNs).toBe(false)
    expect(pairShown(o, tnf)).toBe(true)
  })
  it('Hide ns can be switched on and off on its own', () => {
    expect(pairActions.hideNs({ ...DEFAULT_PLOT }, true).hideNs).toBe(true)
    expect(pairActions.hideNs({ ...DEFAULT_PLOT, hideNs: true }, false).hideNs).toBe(false)
    expect(pairActions.none({ ...DEFAULT_PLOT }, ['A vs B', 'C vs B']).hiddenPairs).toEqual(['A vs B', 'C vs B'])
  })
})

describe('the minimum figure width applies only to an automatic width', () => {
  const dots = { ...DEFAULT_PLOT, kind: 'dots' as const }
  it('a typed width is kept, with a note that groups may overlap', () => {
    const need = minFigWidth(3, 3, dots)
    expect(need).toBeGreaterThan(300)
    const fw = figWidths(3, 3, { ...dots, figW: 300 })
    expect(fw.width).toBe(300)
    expect(fw.minWidth).toBeUndefined()
    expect(fw.narrow).toBe(true)
    expect(fw.needed).toBe(need)
  })
  it('a typed width wide enough: no note', () => {
    expect(figWidths(3, 3, { ...dots, figW: 2000 }).narrow).toBe(false)
  })
  it('an automatic width keeps the groups apart', () => {
    const fw = figWidths(3, 3, dots)
    expect(fw.minWidth).toBe(minFigWidth(3, 3, dots))
    expect(fw.narrow).toBe(false)
    expect(figWidths(3, 3, { ...DEFAULT_PLOT, kind: 'stacked' }).minWidth).toBeUndefined()
  })
})

describe('Test details: the post-hoc p, the across-rows p and the statistic name', () => {
  it('shows the post-hoc p (pRaw) as the adjusted p, and the across-rows value apart', () => {
    expect(benchDetailP({ p: 0.06, pRaw: 0.03 })).toEqual({ post: 0.03, across: 0.06 })
    expect(benchDetailP({ p: 0.03 })).toEqual({ post: 0.03, across: null })
    expect(prismStars(0.03)).toBe('*')
    expect(prismStars(0.06)).toBe('ns')
    expect(prismStars(0.00005)).toBe('****')
  })
  it('names the statistic from the comparisons (q for Tukey and Games-Howell)', () => {
    expect(benchStatNames([{ stat: 5, statName: 'q' }, { stat: 3, statName: 'q' }])).toBe('q')
    expect(benchStatNames([{ stat: 2, statName: 't' }])).toBe('t')
    expect(benchStatNames([{ stat: 2 }])).toBe('t')
    expect(benchStatNames([{ statName: 'q' }])).toBe('t')                         // no statistic: the default
    expect(benchStatNames([{ stat: 2, statName: 't' }, { stat: 4, statName: 'q' }])).toBe('t / q')
  })
})

describe("'Copy as table' with All tables copies every table", () => {
  const tab = (id: string, title: string, v: string): Table => ({ id, title, cols: [{ key: 'item', label: 'Test', kind: 'text' }, { key: 'g0', label: 'Ctrl', kind: 'text' }], rows: [{ item: 'P value', g0: v }] })
  const t1 = tab('a', 'Normality: IL6', '0.40'), t2 = tab('b', 'Normality: TNF', '0.20'), t3 = tab('c', 'Suggested test', 'Welch')
  it('one table: as it is', () => {
    expect(normalityClipboard([t1])).toBe(delimited(t1, '\t'))
  })
  it('several: each under its title, a blank line between', () => {
    const out = normalityClipboard([t1, t2, t3])
    for (const t of [t1, t2, t3]) { expect(out).toContain(t.title); expect(out).toContain(delimited(t, '\t')) }
    expect(out).toContain('0.40\r\n\r\nNormality: TNF')
  })
})
