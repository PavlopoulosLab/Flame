import { strFromU8, unzipSync } from 'fflate'
import { describe, expect, it } from 'vitest'
import { normalityDelimited, normalityMarkdown, normalityTables, normalityText, sheetNames, type GroupNorm, type NormResult } from './normalityReports'

const t = (stat: number | null, p: number | null, status: 'ok' | 'small' | 'invalid' = 'ok') => ({ stat, p, status })
const group = (name: string, o: Partial<GroupNorm> = {}): GroupNorm => ({
  group: name, n: 6, shapiro: null, dagostino: null, anderson: null, ks: null, lognormal: 0.42, passed: true, qq: null,
  tests: { anderson: t(null, null, 'small'), dagostino: t(null, null, 'small'), shapiro: t(0.9312, 0.5861), ks: t(0.21, 0.5) }, ...o,
})
const res = (rows: NormResult['rows'], log = false): NormResult => ({
  groups: ['Control', 'Dex'], log, warnings: ['Small groups: normality tests have little power.'], rows,
  recommendation: { test: 'anova' as never, log: false, label: 'Ordinary one-way ANOVA', why: ['Every group passed the Shapiro-Wilk test.'] },
})

describe('normalityTables', () => {
  it('lays a row out as on screen: tests with statistic, P, verdict and summary, then n, lognormal and equal SDs', () => {
    const tabs = normalityTables(res([{ target: 'FKBP5', groups: [group('Control'), group('Dex', { tests: { ...group('Dex').tests, shapiro: t(0.71, 0.0081) } })], equalSD: { name: 'Brown-Forsythe test', p: 0.31 } }]))
    expect(tabs.map((x) => x.id)).toEqual(['normality', 'suggested_test'])
    const n = tabs[0]
    expect(n.cols.map((c) => c.label)).toEqual(['Test for normal distribution', 'Control', 'Dex'])
    const row = (item: string, k = 0) => n.rows.filter((r) => r.item === item)[k]
    expect(row('W')).toMatchObject({ g0: '0.9312', g1: '0.7100' })
    expect(row('P value', 2)).toMatchObject({ g0: '0.5861', g1: '0.0081' })                 // Shapiro-Wilk is the third test
    expect(row('Passed normality test (alpha=0.05)?', 2)).toMatchObject({ g0: 'Yes', g1: 'No' })
    expect(row('P value summary', 2)).toMatchObject({ g0: 'ns', g1: '**' })
    expect(row('A2*')).toMatchObject({ g0: 'n too small' })
    expect(row('P value', 3)).toMatchObject({ g0: '>0.1000' })                               // KS: only known to be > 0.1
    expect(row('Number of values')).toMatchObject({ g0: '6', g1: '6' })
    expect(row('P(lognormal)')).toMatchObject({ g0: '42%' })
    expect(row('Equal SDs (Brown-Forsythe test)')).toMatchObject({ g0: 'p = 0.3100 ✓' })
    expect(tabs[1].rows.map((r) => r.text)).toEqual(['Ordinary one-way ANOVA', 'the values as given', 'Every group passed the Shapiro-Wilk test.', 'Small groups: normality tests have little power.'])
  })
  it('gives one table per gene, names them by gene and leaves out P(lognormal) on a log scale', () => {
    const tabs = normalityTables(res([{ target: 'FKBP5', groups: [group('Control')] }, { target: 'IL6', groups: [group('Control')] }], true))
    expect(tabs.map((x) => x.title)).toEqual(['Normality: FKBP5', 'Normality: IL6', 'Suggested test'])
    expect(tabs[0].cols[0].label).toBe('FKBP5')
    expect(tabs[0].rows.some((r) => r.item === 'P(lognormal)')).toBe(false)
    expect(tabs[2].rows[0].text).toBe('Ordinary one-way ANOVA')
  })
})

describe('normality exports', () => {
  const tabs = normalityTables(res([{ target: 'FKBP5', groups: [group('Control'), group('Dex')] }, { target: 'IL6', groups: [group('Control'), group('Dex')] }]))
  it('CSV of one table is text, of several a zip with one file each', () => {
    const one = normalityDelimited([tabs[0]], ',') as string
    expect(one.split('\r\n')[0]).toBe('FKBP5,Control,Dex')
    expect(one).toContain('Anderson-Darling test,,')
    const zip = unzipSync(normalityDelimited(tabs, '\t') as Uint8Array)
    expect(Object.keys(zip)).toEqual(['flame_normality_1.tsv', 'flame_normality_2.tsv', 'flame_suggested_test.tsv'])
    expect(strFromU8(zip['flame_normality_2.tsv']).split('\r\n')[0]).toBe('IL6\tControl\tDex')
  })
  it('text and Markdown carry every table', () => {
    expect(normalityText(tabs)).toMatch(/NORMALITY: FKBP5[\s\S]*NORMALITY: IL6[\s\S]*SUGGESTED TEST/)
    expect(normalityMarkdown(tabs)).toContain("| D'Agostino & Pearson test |  |  |")
  })
  it('sheet names follow Excel rules', () => {
    expect(sheetNames(['Normality: a/b', 'x'.repeat(40), 'x'.repeat(40)])).toEqual(['Normality  a b', 'x'.repeat(31), `${'x'.repeat(27)} (2)`])
  })
})
