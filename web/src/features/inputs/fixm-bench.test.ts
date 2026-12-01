import { describe, expect, it, vi } from 'vitest'
import { benchFigure, DEFAULT_PLOT, type FigInput, type FigTarget, type PlotOpts } from './benchPlot'
import { benchCompOf, keepGroupSetup } from './BenchInput'

// BenchInput draws with Plotly, which needs a browser: only its pure helpers are tested here.
vi.mock('plotly.js-dist-min', () => ({ default: {} }))

const sd = (xs: number[]) => { const m = xs.reduce((a, b) => a + b, 0) / xs.length; return Math.sqrt(xs.reduce((a, b) => a + (b - m) ** 2, 0) / (xs.length - 1)) }
const summ = (g: string, xs: number[]) => { const n = xs.length, m = xs.reduce((a, b) => a + b, 0) / n; return { group: g, n, mean: m, sd: sd(xs), sem: sd(xs) / Math.sqrt(n) } }
const target = (gs: Record<string, number[]>, summary = Object.entries(gs).map(([g, xs]) => summ(g, xs))): FigTarget => ({
  target: 'value', values: Object.entries(gs).flatMap(([g, xs]) => xs.map((value, i) => ({ group: g, sample: `${g} ${i + 1}`, value }))), summary })
type Lay = { yaxis: { range: number[] } }
type Trace = { type: string; error_y?: { array: number[]; arrayminus: number[] } }

describe('M58: a log axis does not stretch down to 1e-12', () => {
  const res: FigInput = { groups: ['A', 'B'], control: 'A', logScale: false, targets: [target({ A: [1, 1.2, 0.9], B: [1, 2, 30] })] }
  const fig = (o: Partial<PlotOpts>) => benchFigure(res, { ...DEFAULT_PLOT, ...o }, () => '#000000', 'Value')
  it('mean − SD below 0 (scatter dot plot, Mean ± SD)', () => {
    const r = (fig({ kind: 'dots', logY: true, errBar: 'sd' }).layout as unknown as Lay).yaxis.range
    expect(r[0]).toBeGreaterThan(-1)                                    // about log10(0.9), not -12.6
    expect(r[0]).toBeLessThan(Math.log10(0.9))
  })
  it('a zero value among the points', () => {
    const z: FigInput = { ...res, targets: [target({ A: [0, 1.2, 0.9], B: [1, 2, 3] })] }
    const r = (benchFigure(z, { ...DEFAULT_PLOT, kind: 'box', logY: true }, () => '#000000', 'Value').layout as unknown as Lay).yaxis.range
    expect(r[0]).toBeGreaterThan(-1)
  })
  it('a linear axis is unchanged', () => {
    const r = (fig({ kind: 'dots', errBar: 'sd' }).layout as unknown as Lay).yaxis.range
    expect(r[0]).toBeLessThan(0)                                         // mean − SD of B is below 0
  })
})

describe('M59: on a log scale the bars are geometric means with multiplicative error bars', () => {
  const l2 = (xs: number[]) => xs.map(Math.log2)
  const geo = (g: string, xs: number[]) => {
    const l = l2(xs), m = l.reduce((a, b) => a + b, 0) / l.length
    return { ...summ(g, xs), mean: 2 ** m, log2Mean: m, log2Sd: sd(l), log2Sem: sd(l) / Math.sqrt(l.length) }
  }
  const res: FigInput = { groups: ['Ctrl', 'T'], control: 'Ctrl', logScale: true,
    targets: [target({ Ctrl: [1, 2, 0.5], T: [8, 16, 4] }, [geo('Ctrl', [1, 2, 0.5]), geo('T', [8, 16, 4])])] }
  it('bar heights and uneven error bars', () => {
    const bars = benchFigure(res, { ...DEFAULT_PLOT, kind: 'bar', errBar: 'sd' }, () => '#000000', 'Fold change').data.filter((t) => (t as Trace).type === 'bar') as unknown as (Trace & { y: number[] })[]
    expect(bars[0].y[0]).toBeCloseTo(1, 10)                             // the control at 1
    expect(bars[1].y[0]).toBeCloseTo(8, 10)                             // = the fold change of the comparison
    expect(bars[1].error_y!.array[0]).toBeCloseTo(16 - 8, 10)           // SD of log2 = 1: from 8/2 to 8*2
    expect(bars[1].error_y!.arrayminus[0]).toBeCloseTo(8 - 4, 10)
  })
  it('without log2 fields the bars stay symmetric', () => {
    const lin: FigInput = { ...res, logScale: false, targets: [target({ Ctrl: [1, 2, 3], T: [4, 5, 6] })] }
    const bar = benchFigure(lin, { ...DEFAULT_PLOT, kind: 'bar', errBar: 'sd' }, () => '#000000', 'Value').data.find((t) => (t as Trace).type === 'bar') as unknown as Trace
    expect(bar.error_y!.array[0]).toBeCloseTo(1, 10)
    expect(bar.error_y!.arrayminus[0]).toBeCloseTo(1, 10)
  })
})

describe('M61: the comparison to save falls back to one still offered', () => {
  it('a stale comparison is replaced by the first one', () => {
    expect(benchCompOf(['Control vs Dex'], 'Dex vs Control')).toBe('Control vs Dex')
    expect(benchCompOf(['A vs C', 'B vs C'], 'B vs C')).toBe('B vs C')
    expect(benchCompOf(['A vs C'], undefined)).toBe('A vs C')
  })
})

describe('M66: editing the table keeps the grouping when the sample columns are the same', () => {
  const p = { layout: 'grouped' as const, samples: ['S1', 'S2', 'S3'], guess: ['', '', ''], rowNames: ['G1'], maxGroups: 24 }
  it('same layout and samples: keep', () => {
    expect(keepGroupSetup(p, { ...p, rowNames: ['G1', 'G2'] })).toBe(true)
  })
  it('a new table: rebuild', () => {
    expect(keepGroupSetup(null, p)).toBe(false)
    expect(keepGroupSetup(p, { ...p, samples: ['S1', 'S2', 'S4'] })).toBe(false)
    expect(keepGroupSetup(p, { ...p, layout: 'column' })).toBe(false)
  })
})
