import { describe, expect, it } from 'vitest'
import { resultTables, type ExportResult } from './benchReports'
import { DEFAULT_STAT, offeredTests, resolvePosthoc, resolveTest, validTest } from './benchTests'

describe('H11/H12: only a test offered now is shown and sent', () => {
  it('a hidden, stale test counts as auto', () => {
    expect(validTest('t_ratio', 2, 1, false)).toBe('auto')        // ratio paired t after "test on log2 scale" / ΔΔCt
    expect(validTest('t_ratio', 2, 1, true)).toBe('t_ratio')
    expect(validTest('t_unpaired', 3, 1, true)).toBe('auto')      // a two-group test after a third group was added
    expect(validTest('anova', 2, 1, true)).toBe('auto')           // a many-group test after the groups dropped to 2
    expect(validTest('twoway', 3, 1, true)).toBe('auto')          // two-way ANOVA with a single row
    expect(validTest('twoway', 3, 2, true)).toBe('twoway')
    expect(validTest('one_sample_t', 2, 1, false)).toBe('one_sample_t')
    expect(validTest('auto', 3, 1, false)).toBe('auto')
    expect(offeredTests(2, 1, false).map((t) => t.id)).not.toContain('t_ratio')
  })
  it('what is sent follows the validated test (test and post hoc)', () => {
    const s = { ...DEFAULT_STAT, test: 't_ratio' as const }
    expect(resolveTest(validTest(s.test, 2, 1, false), 2)).toBe('t_welch')
    const k = { ...DEFAULT_STAT, test: 'kruskal' as const, posthoc: 'dunn' as const }
    expect(resolvePosthoc({ ...k, test: validTest(k.test, 3, 1, true) }, 3)).toBe('dunn')
    const w = { ...DEFAULT_STAT, test: 'welch_anova' as const }     // stale after dropping to 2 groups: no post hoc
    expect(resolvePosthoc({ ...w, test: validTest(w.test, 2, 1, true) }, 2)).toBeNull()
  })
})

describe('H14: comparisons adjusted across rows', () => {
  const tg = (target: string, p: number, pRaw: number, pAcross: number, extra = false): ExportResult['targets'][number] => ({
    target, values: [], summary: [], omnibus: { name: 'ordinary one-way ANOVA', p: 0.01, pAcross, detail: 'F(2, 6) = 9' },
    comparisons: [{ a: 'Trt', b: 'Ctrl', diff: 1, lo: null, hi: null, p, pRaw, stars: p < 0.05 ? '*' : 'ns' },
      ...(extra ? [{ a: 'Other', b: 'Ctrl', diff: 0.1, lo: null, hi: null, p: 0.9, pRaw: 0.45, stars: 'ns' }] : [])],
  })
  const base = { groups: ['Ctrl', 'Trt'], control: 'Ctrl', logScale: false, sentence: '', methods: '', across: 'holm' as const }
  it('p is the raw value, the across-rows column the adjusted one (what the stars use)', () => {
    const c = resultTables({ ...base, targets: [tg('G1', 0.17, 0.0085, 0.17), tg('G2', 0.02, 0.001, 0.02)] })[0]
    expect(c.rows[0]).toMatchObject({ target: 'G1', p: 0.0085, across: 0.17, stars: 'ns' })
    expect(c.cols.map((x) => x.key)).not.toContain('testpAcross')
  })
  it('several comparisons per row: each its own adjusted p, the main test p in its own column', () => {
    const c = resultTables({ ...base, groups: ['Ctrl', 'Trt', 'Other'], targets: [tg('G1', 0.17, 0.0085, 0.06, true), tg('G2', 0.02, 0.001, 0.03, true)] })[0]
    expect(c.cols.find((x) => x.key === 'testpAcross')?.label).toBe('Test p (Holm across rows)')
    expect(c.rows[1]).toMatchObject({ target: 'G1', comparison: 'Other vs Ctrl', p: 0.45, across: 0.9, testp: 0.01, testpAcross: 0.06 })
  })
  it('no pRaw (older results): as before', () => {
    const c = resultTables({ ...base, targets: [{ ...tg('G1', 0.01, 0, 0.02), comparisons: [{ a: 'Trt', b: 'Ctrl', diff: 1, lo: null, hi: null, p: 0.01, stars: '*' }] }] })[0]
    expect(c.rows[0]).toMatchObject({ p: 0.01, across: 0.02 })
  })
})
