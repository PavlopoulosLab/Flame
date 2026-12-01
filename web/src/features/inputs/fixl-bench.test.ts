import { describe, expect, it, vi } from 'vitest'
import { benchFigure, DEFAULT_PLOT, type FigInput, type FigTarget, type PlotOpts } from './benchPlot'
import { benchCanStack, benchExampleLoading, benchTestArgs } from './BenchInput'
import { clampFigH } from './BenchPlotControls'
import { exportChoice } from './BenchExport'
import { resultTables, type ExportResult } from './benchReports'
import { DEFAULT_STAT } from './benchTests'

// The components draw with Plotly, which needs a browser: only their pure helpers are tested here.
vi.mock('plotly.js-dist-min', () => ({ default: {} }))

const summ = (g: string, xs: number[]) => { const n = xs.length, m = xs.reduce((a, b) => a + b, 0) / n; return { group: g, n, mean: m, sd: 1, sem: 0.5 } }
const target = (name: string, gs: Record<string, number[]>): FigTarget => ({
  target: name, values: Object.entries(gs).flatMap(([g, xs]) => xs.map((value, i) => ({ group: g, sample: `${g} ${i + 1}`, value }))),
  summary: Object.entries(gs).map(([g, xs]) => summ(g, xs)) })
type Axis = { range?: (number | null)[]; autorange?: string | boolean; rangemode?: string; type?: string; categoryorder?: string; categoryarray?: string[] }
const axes = (f: ReturnType<typeof benchFigure>) => f.layout as unknown as { xaxis: Axis; yaxis: Axis; yaxis2?: Axis }

describe('L50: Auto is sent as auto, so the server picks the test for the groups it finds', () => {
  it('auto stays auto, whatever the client counts', () => {
    expect(benchTestArgs(DEFAULT_STAT, 3).test).toBe('auto')
    expect(benchTestArgs(DEFAULT_STAT, 2).test).toBe('auto')
  })
  it('a chosen test and the post hoc test are sent as before', () => {
    expect(benchTestArgs({ ...DEFAULT_STAT, test: 'kruskal' }, 3)).toEqual({ test: 'kruskal', posthoc: 'dunn' })
    expect(benchTestArgs(DEFAULT_STAT, 3).posthoc).toBe('dunnett')
    expect(benchTestArgs({ ...DEFAULT_STAT, compare: 'all' }, 3).posthoc).toBe('tukey')
    expect(benchTestArgs(DEFAULT_STAT, 2).posthoc).toBe('auto')
  })
})

describe('L51: the figure height is clamped once the edit is done', () => {
  it('a typed value within range is kept', () => {
    expect(clampFigH('450')).toBe(450)
    expect(clampFigH('1600')).toBe(1600)
  })
  it('out of range or empty', () => {
    expect(clampFigH('4')).toBe(200)
    expect(clampFigH('2005')).toBe(1600)
    expect(clampFigH('')).toBe(420)
  })
})

describe('L52: a table that no longer exists is exported as everything', () => {
  const oneWay: ExportResult = { groups: ['A', 'B', 'C'], control: 'A', logScale: false, sentence: '', methods: '', anova2: null,
    targets: [{ target: 'value', values: [{ group: 'A', sample: 'A 1', value: 1 }], summary: [{ group: 'A', n: 1, mean: 1, sd: null, sem: null }],
      comparisons: [{ a: 'B', b: 'A', diff: 1, lo: 0, hi: 2, p: 0.04, stars: '*' }] }] }
  const ids = resultTables(oneWay).map((t) => t.id)
  it('the two-way table after a one-way test', () => {
    expect(ids).not.toContain('anova2')
    expect(exportChoice('anova2', ids)).toBe('all')
  })
  it('a table that exists stays chosen', () => {
    expect(exportChoice(ids[1], ids)).toBe(ids[1])
    expect(exportChoice('all', ids)).toBe('all')
  })
})

describe("L55: 'Analyse with this test' keeps an example's normalising row", () => {
  it('western and luciferase examples', () => {
    expect(benchExampleLoading('bench_western')).toBe('ACTB')
    expect(benchExampleLoading('bench_luciferase')).toBe('Renilla luciferase (control)')
  })
  it('other examples and own tables have none', () => {
    expect(benchExampleLoading('bench_facs')).toBe('')
    expect(benchExampleLoading('')).toBe('')
  })
})

describe("L56: only 'Y from' or only 'Y to' is applied, the other bound stays automatic", () => {
  const res: FigInput = { groups: ['V', 'D'], control: 'V', logScale: false, targets: [target('value', { V: [95, 100, 105], D: [40, 45, 50] })] }
  const fig = (o: Partial<PlotOpts>) => benchFigure(res, { ...DEFAULT_PLOT, ...o }, () => '#000000', 'Value')
  const auto = axes(fig({})).yaxis.range!
  it('bars: Y from only', () => {
    const r = axes(fig({ yMin: '30' })).yaxis.range!
    expect(r[0]).toBe(30)
    expect(r[1]).toBe(auto[1])
  })
  it('bars: Y to only', () => {
    const r = axes(fig({ yMax: '150' })).yaxis.range!
    expect(r).toEqual([auto[0], 150])
  })
  it('both, and a bound above the other is ignored as before', () => {
    expect(axes(fig({ yMin: '30', yMax: '150' })).yaxis.range).toEqual([30, 150])
    expect(axes(fig({ yMin: '500' })).yaxis.range).toEqual(auto)
  })
  it('log axis: in log10 units', () => {
    const r = axes(fig({ logY: true, yMin: '10' })).yaxis.range!
    expect(r[0]).toBeCloseTo(1)
  })
  it('axis break: Y to sets the top', () => {
    const b = fig({ brk: 'custom', brkFrom: '55', brkTo: '90', yMax: '200' })
    expect(b.broken).toEqual([55, 90])
    expect(axes(b).yaxis2!.range![1]).toBe(200)
    expect(axes(fig({ brk: 'custom', brkFrom: '55', brkTo: '90', yMin: '30' })).yaxis2!.range![1]).toBe(axes(fig({ brk: 'custom', brkFrom: '55', brkTo: '90' })).yaxis2!.range![1])
  })
  const st: FigInput = { groups: ['0', '24'], control: '0', logScale: false, targets: [target('G1', { 0: [60, 62], 24: [30, 32] }), target('G2/M', { 0: [20, 22], 24: [50, 52] })] }
  const sfig = (o: Partial<PlotOpts>) => axes(benchFigure(st, { ...DEFAULT_PLOT, kind: 'stacked', ...o }, () => '#000000', 'Percentage')).yaxis
  it('stacked: Y from only, Y to only, both', () => {
    expect(sfig({ yMin: '20' })).toMatchObject({ range: [20, null], autorange: 'max' })
    expect(sfig({ yMax: '120' })).toMatchObject({ range: [null, 120], autorange: 'min' })
    expect(sfig({ yMin: '0', yMax: '120' }).range).toEqual([0, 120])
    expect(sfig({}).range).toBeUndefined()
  })
})

describe('L57: stacked bars with numeric group names are on a category axis', () => {
  const st: FigInput = { groups: ['0', '24', '48'], control: '0', logScale: false,
    targets: [target('G0/G1', { 0: [60, 61], 24: [40, 41], 48: [20, 21] }), target('S', { 0: [20, 21], 24: [20, 21], 48: [20, 21] })] }
  it('category axis in the group order', () => {
    const x = axes(benchFigure(st, { ...DEFAULT_PLOT, kind: 'stacked' }, () => '#000000', 'Percentage')).xaxis
    expect(x.type).toBe('category')
    expect(x.categoryorder).toBe('array')
    expect(x.categoryarray).toEqual(['0', '24', '48'])
  })
})

describe('L58: stacked bars are offered only with two or more tested rows', () => {
  it('reference genes ticked leave one row', () => {
    expect(benchCanStack(['GAPDH', 'ACTB', 'FKBP5'], 'qpcr', [], '')).toBe(true)
    expect(benchCanStack(['GAPDH', 'ACTB', 'FKBP5'], 'qpcr', ['GAPDH', 'ACTB'], '')).toBe(false)
  })
  it('a normalising row on a 2-row table', () => {
    expect(benchCanStack(['ACTB', 'pAKT'], 'western', [], 'ACTB')).toBe(false)
    expect(benchCanStack(['ACTB', 'pAKT', 'AKT'], 'western', [], 'ACTB')).toBe(true)
  })
})
