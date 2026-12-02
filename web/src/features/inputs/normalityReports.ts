// Bench Data, "Which test?": the normality tables as on screen (GraphPad Prism's layout) and their export.
import { buildXlsx } from '../../lib/xlsx'
import type { TestId } from './benchTests'
import { delimited, textTable, zipTables, type Table } from './benchReports'

export interface NormTest { stat: number | null; p: number | null; status: 'ok' | 'small' | 'invalid' }
export interface GroupNorm {
  tests: { anderson: NormTest; dagostino: NormTest; shapiro: NormTest; ks: NormTest }
  group: string; n: number; shapiro: number | null; dagostino: number | null; anderson: number | null; ks: number | null
  lognormal: number | null; passed: boolean | null; qq: { theoretical: number[]; sample: number[] } | null
}
export interface NormResult {
  groups: string[]; log: boolean; warnings: string[]
  rows: { target: string; groups: GroupNorm[]; equalSD?: { name: string; p: number } | null }[]
  recommendation: { test: TestId; log: boolean; label: string; why: string[] }
}

/** Prism's layout: 4 decimals, "<0.0001"; the Kolmogorov–Smirnov p-value is only known to be > 0.1 above that. */
export const pPrism = (p: number | null, ks = false) => (p == null || !Number.isFinite(p) ? '' : p < 0.0001 ? '<0.0001' : ks && p > 0.1 ? '>0.1000' : p.toFixed(4))
export const stars = (p: number) => (p < 0.0001 ? '****' : p < 0.001 ? '***' : p < 0.01 ? '**' : p < 0.05 ? '*' : 'ns')
export const PRISM_TESTS: { key: 'anderson' | 'dagostino' | 'shapiro' | 'ks'; name: string; stat: string }[] = [
  { key: 'anderson', name: 'Anderson-Darling test', stat: 'A2*' }, { key: 'dagostino', name: "D'Agostino & Pearson test", stat: 'K2' },
  { key: 'shapiro', name: 'Shapiro-Wilk test', stat: 'W' }, { key: 'ks', name: 'Kolmogorov-Smirnov test', stat: 'KS distance' }]
export const statTxt = (t: NormTest, ks: boolean) => t.status === 'invalid' && t.stat == null ? 'Invalid input data' : t.status === 'small' ? 'n too small' : t.stat == null ? '' : t.stat.toFixed(ks ? 3 : 4)
export const passMark = (p: number | null | undefined) => (p == null || !Number.isFinite(p) ? '' : p >= 0.05 ? ' ✓' : ' ✗')

/**
 * One table per row (gene or readout), laid out as on screen and in Prism: a first column with the test and the
 * quantity, then one column per group. Cells are the text shown on screen, so the files match what the user sees.
 */
export function normalityTables(res: NormResult): Table[] {
  const tables = res.rows.map((rw, i): Table => {
    const cols = [{ key: 'item', label: res.rows.length > 1 ? rw.target : 'Test for normal distribution', kind: 'text' as const },
      ...rw.groups.map((g, j) => ({ key: `g${j}`, label: g.group, kind: 'text' as const }))]
    const line = (item: string, cell: (g: GroupNorm) => string) => ({ item, ...Object.fromEntries(rw.groups.map((g, j) => [`g${j}`, cell(g)])) })
    const rows: Table['rows'] = PRISM_TESTS.flatMap((t) => {
      const ks = t.key === 'ks'
      return [
        { item: t.name },
        line(t.stat, (g) => statTxt(g.tests[t.key], ks)),
        line('P value', (g) => pPrism(g.tests[t.key].p, ks)),
        line('Passed normality test (alpha=0.05)?', (g) => { const p = g.tests[t.key].p; return p == null ? '' : p > 0.05 ? 'Yes' : 'No' }),
        line('P value summary', (g) => { const p = g.tests[t.key].p; return p == null ? '' : stars(p) }),
      ]
    })
    rows.push(line('Number of values', (g) => String(g.n)))
    if (!res.log) rows.push(line('P(lognormal)', (g) => (g.lognormal == null ? '' : `${Math.round(g.lognormal * 100)}%`)))
    if (rw.equalSD) rows.push({ item: `Equal SDs (${rw.equalSD.name})`, g0: `p = ${pPrism(rw.equalSD.p)}${passMark(rw.equalSD.p)}` })
    return { id: res.rows.length > 1 ? `normality_${i + 1}` : 'normality', title: res.rows.length > 1 ? `Normality: ${rw.target}` : 'Normality tests', cols, rows }
  })
  const r = res.recommendation
  tables.push({
    id: 'suggested_test', title: 'Suggested test',
    cols: [{ key: 'item', label: 'Item', kind: 'text' }, { key: 'text', label: 'Text', kind: 'text' }],
    rows: [{ item: 'Suggested test', text: `${r.label}${r.log ? ', on a log2 scale' : ''}` }, { item: 'Values tested', text: res.log ? 'log2 of the values' : 'the values as given' },
      ...r.why.map((w) => ({ item: 'Why', text: w })), ...res.warnings.map((w) => ({ item: 'Warning', text: w }))],
  })
  return tables
}

/** Sheet names: at most 31 characters, none of []:*?/\ and all different (Excel's rules). */
export function sheetNames(titles: string[]): string[] {
  const used = new Set<string>()
  return titles.map((t) => {
    const base = t.replace(/[[\]:*?/\\]/g, ' ').trim().slice(0, 31) || 'Sheet'
    let name = base, k = 2
    while (used.has(name.toLowerCase())) { const suffix = ` (${k++})`; name = base.slice(0, 31 - suffix.length) + suffix }
    used.add(name.toLowerCase())
    return name
  })
}

export function normalityXlsx(tables: Table[]): Uint8Array {
  const names = sheetNames(tables.map((t) => t.title))
  return buildXlsx(tables.map((t, i) => ({ name: names[i], columns: t.cols.map((c) => c.label),
    rows: t.rows.map((r) => Object.fromEntries(t.cols.map((c) => [c.label, r[c.key] ?? '']))) })))
}

const date = () => new Date().toISOString().slice(0, 10)
export function normalityText(tables: Table[]): string {
  return [`Normality tests (Flame, Bench Data), ${date()}`, '', ...tables.flatMap((t) => [t.title.toUpperCase(), textTable(t), ''])].join('\n')
}
const mdCell = (s: string) => s.replace(/\|/g, '\\|')
export function normalityMarkdown(tables: Table[]): string {
  const md = (t: Table) => [`| ${t.cols.map((c) => mdCell(c.label)).join(' | ')} |`, `| ${t.cols.map(() => '---').join(' | ')} |`,
    ...t.rows.map((r) => `| ${t.cols.map((c) => mdCell(String(r[c.key] ?? ''))).join(' | ')} |`)].join('\n')
  return ['# Normality tests', '', `Flame, Bench Data, ${date()}`, '', ...tables.flatMap((t) => [`## ${t.title}`, '', md(t), ''])].join('\n')
}
/** One table as CSV/TSV, or several as a zip of files. */
export const normalityDelimited = (tables: Table[], sep: ',' | '\t') => (tables.length === 1 ? delimited(tables[0], sep) : zipTables(tables, sep))
