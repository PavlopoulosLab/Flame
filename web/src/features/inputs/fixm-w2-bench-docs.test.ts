import { describe, expect, it } from 'vitest'
import { resultTables, type ExportResult } from './benchReports'
import benchInputSrc from './BenchInput.tsx?raw'
import normalitySrc from './BenchNormality.tsx?raw'
import statsSrc from '../compare/Statistics.tsx?raw'
import infoSrc from '../../pages/Info.tsx?raw'
import helpSrc from '../../pages/Help.tsx?raw'

const vals = (g: string, xs: number[]) => xs.map((value, i) => ({ group: g, sample: `${g} ${i + 1}`, value }))

describe('M59: on a log scale the descriptive table gives the geometric mean', () => {
  const base: ExportResult = {
    groups: ['Ctrl', 'T'], control: 'Ctrl', logScale: true, sentence: '', methods: '',
    targets: [{ target: 'G1', values: [...vals('Ctrl', [1, 2, 0.5]), ...vals('T', [8, 16, 4])], summary: [],
      comparisons: [{ a: 'T', b: 'Ctrl', diff: 3, lo: 1, hi: 5, p: 0.02, stars: '*', fold: 8 }] }],
  }
  it('mean and CI are back-transformed from log2, SD and SEM are of the log2 values', () => {
    const d = resultTables(base)[1]
    expect(d.cols.map((c) => c.label)).toEqual(expect.arrayContaining(['Geometric mean', 'log2 SD', 'log2 SEM', '95% CI of geometric mean, low']))
    const c = d.rows.find((r) => r.group === 'Ctrl')!, t = d.rows.find((r) => r.group === 'T')!
    expect(c.mean).toBeCloseTo(1)                                       // the control sits at 1, as in the figure
    expect(t.mean).toBeCloseTo(8)                                       // equals the comparison's fold change
    expect(t.sd).toBeCloseTo(1)                                         // sd(log2(c(8, 16, 4))) = sd(3, 4, 2)
    expect(t.sem).toBeCloseTo(1 / Math.sqrt(3))
    expect(t.cilo).toBeCloseTo(2 ** (3 - 4.303 / Math.sqrt(3)))
    expect(t.cihi).toBeCloseTo(2 ** (3 + 4.303 / Math.sqrt(3)))
    expect(t).toMatchObject({ median: 8, min: 4, max: 16 })             // on the fold-change scale
  })
  it('values as given keep the arithmetic mean', () => {
    const d = resultTables({ ...base, logScale: false })[1]
    expect(d.cols.map((c) => c.label)).toContain('Mean')
    expect(d.rows.find((r) => r.group === 'T')!.mean).toBeCloseTo(28 / 3)
  })
  it('the descriptive summary in Bench Data says geometric mean on a log scale', () => {
    expect(benchInputSrc).toMatch(/res\.logScale \? 'n, geometric mean, log2 SD and SEM/)
  })
})

describe('X3: one-sample tests of several groups corrected across rows', () => {
  const tg = (target: string, pA: number, pRawA: number, pB: number, pRawB: number): ExportResult['targets'][number] => ({
    target, values: [], summary: [], omnibus: { name: 'one-sample t test', p: NaN },
    comparisons: [{ a: 'A', b: 'value', diff: 1, lo: null, hi: null, p: pA, pRaw: pRawA, stars: '' },
      { a: 'B', b: 'value', diff: 1, lo: null, hi: null, p: pB, pRaw: pRawB, stars: '' }],
  })
  it('shows the corrected p beside the raw one, with no empty main-test column', () => {
    const c = resultTables({ groups: ['Ctrl', 'A', 'B'], control: 'Ctrl', logScale: false, sentence: '', methods: '', across: 'holm', hypothetical: 1,
      targets: [tg('G1', 0.04, 0.02, 0.5, 0.3), tg('G2', 0.6, 0.6, 0.02, 0.01)] })[0]
    expect(c.cols.map((x) => x.key)).toContain('across')
    expect(c.cols.map((x) => x.key)).not.toContain('testpAcross')
    expect(c.rows[0]).toMatchObject({ target: 'G1', comparison: 'A vs 1', p: 0.02, across: 0.04 })
  })
  it('the on-screen table shows the column when only the comparisons carry pRaw', () => {
    expect(benchInputSrc).toMatch(/acrossCol = tested\.some\(\(t\) => t\.omnibus\?\.pAcross != null \|\| t\.comparisons!\.some\(\(c\) => c\.pRaw != null\)\)/)
  })
})

describe('M65: Column / Grouped layout toggle', () => {
  it('Bench Data sends the chosen layout to samples, analyse and the normality step', () => {
    expect(benchInputSrc).toMatch(/<Segmented label="Table layout"/)
    expect(benchInputSrc).toMatch(/'\/inputs\/bench\/samples', \{ body: \{ text, fileName, \.\.\.\(layoutPick !== 'auto' \? \{ layout: layoutPick \} : \{\}\) \} \}/)
    expect(benchInputSrc).toMatch(/'\/inputs\/bench\/analyse', \{ body: \{ text, fileName, \.\.\.\(a\.layout !== 'auto' \? \{ layout: a\.layout \} : \{\}\)/)
    expect(benchInputSrc).toMatch(/<BenchNormality [^>]*layout=\{layoutPick === 'auto' \? undefined : layoutPick\}/)
    expect(benchInputSrc).toMatch(/\}, \[text, fileName, layoutPick\]\)/)              // a new choice reads the table again
  })
  it('the normality step sends it only when set, and its results follow it', () => {
    expect(normalitySrc).toMatch(/layout\?: 'column' \| 'grouped'/)
    expect(normalitySrc).toMatch(/\{ text, fileName, log, matched, \.\.\.\(layout \? \{ layout \} : \{\}\)/)
    expect(normalitySrc).toMatch(/const data = JSON\.stringify\(\[text, groupsBody, layout \?\? ''\]\)/)
  })
})

describe('M21 and M78: docs and labels match the code', () => {
  const text = (s: string) => s.replace(/<[^>]+>/g, '')
  it('pathway activity does not offer KEGG', () => {
    const line = infoSrc.split('\n').find((l) => l.includes('/inputs/expression/activity'))!
    expect(line).toContain('sources = HALLMARK, REAC, WP, GO:BP.')
    expect(line).not.toContain('KEGG')
  })
  it('term size: Kruskal–Wallis on terms one run found; significance: Friedman or paired Wilcoxon on terms every run found', () => {
    const help = text(helpSrc)
    expect(help).not.toContain('Kruskal–Wallis for term size (broad vs specific) and for significance')
    expect(help).toMatch(/Kruskal–Wallis for term size \(broad vs specific\), on the terms only one run found/)
    expect(help).toMatch(/Friedman for significance, on the terms every run found \(with two runs, the paired Wilcoxon test\)/)
    expect(infoSrc).toMatch(/Kruskal–Wallis, Friedman, concordance/)
    expect(statsSrc).not.toContain('of found terms')
    expect(statsSrc).toContain('The terms each run found alone differ in size')
    expect(statsSrc).toContain('Some runs give the shared terms systematically smaller p-values.')
  })
})
