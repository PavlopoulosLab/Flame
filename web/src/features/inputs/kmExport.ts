// Kaplan–Meier curves as tables: one row per time and group (at risk, events, censored, survival and its 95% CI),
// the numbers at risk at the axis ticks, and a summary per group with the tests. TSV, CSV or Excel.
import { buildXlsx } from '../../lib/xlsx'

export interface KmGroupData {
  group: string; n: number; events: number; median: number | null; time: number[]; surv: number[]; lower: (number | null)[]; upper: (number | null)[]
  nrisk?: number[]; nevent?: number[]; ncens?: number[]; atRisk: number[]
}
export interface KmData {
  groups: KmGroupData[]; ticks: number[]; logrank: { chisq: number; df: number; p: number }
  hr?: { hr: number; lo: number; hi: number; p: number; of: string; vs: string } | null
}
type Cell = string | number | null
export interface KmTable { name: string; columns: string[]; rows: Cell[][] }

// The server drops the brackets of one-element vectors (a group with one time, one censored sample), so make them arrays again.
const KM_VECTORS = ['time', 'surv', 'lower', 'upper', 'nrisk', 'nevent', 'ncens', 'censorTime', 'censorSurv', 'atRisk'] as const
const asArray = (v: unknown) => (Array.isArray(v) ? v : v === undefined ? v : [v])
export function kmArrays<R extends { groups: object[]; ticks: unknown }>(r: R): R {
  return { ...r, ticks: asArray(r.ticks) ?? [], groups: r.groups.map((g) => {
    const o: Record<string, unknown> = { ...g }
    for (const k of KM_VECTORS) if (k in o) o[k] = asArray(o[k])
    return o
  }) } as R
}

/** A short signature of a whole text (length and FNV-1a hash), to notice any edit, not only one that changes the length. */
export function textSig(s: string): string {
  let h = 0x811c9dc5
  for (let i = 0; i < s.length; i++) h = Math.imul(h ^ s.charCodeAt(i), 0x01000193)
  return `${s.length}:${(h >>> 0).toString(36)}`
}

/** Only the newest request may show its answer: next() starts one, drop() makes the one in flight stale. */
export function requestGate() {
  let n = 0
  return { next: () => ++n, drop: () => { n++ }, isCurrent: (id: number) => id === n }
}

/** The three tables: curves (long format), numbers at risk, summary. */
export function kmTables(r0: KmData, timeLabel: string): KmTable[] {
  const r = kmArrays(r0)
  const curves: KmTable = {
    name: 'Curves', columns: ['Group', timeLabel, 'At risk', 'Events', 'Censored', 'Survival', '95% CI low', '95% CI high'],
    rows: r.groups.flatMap((g) => g.time.map((t, i) => [g.group, t, g.nrisk?.[i] ?? null, g.nevent?.[i] ?? null, g.ncens?.[i] ?? null, g.surv[i], g.lower[i], g.upper[i]])),
  }
  const risk: KmTable = { name: 'Number at risk', columns: ['Group', ...r.ticks.map((t) => `${timeLabel} ${t}`)], rows: r.groups.map((g) => [g.group, ...g.atRisk]) }
  const summary: KmTable = {
    name: 'Summary', columns: ['Group', 'Samples', 'Events', 'Median survival', 'Log-rank chi-square', 'df', 'Log-rank p', 'Hazard ratio', 'HR 95% CI low', 'HR 95% CI high', 'Cox p'],
    rows: r.groups.map((g, i) => [g.group, g.n, g.events, g.median ?? 'not reached',
      ...(i === 0 ? [r.logrank.chisq, r.logrank.df, r.logrank.p] : [null, null, null]),
      ...(r.hr && g.group === r.hr.of ? [r.hr.hr, r.hr.lo, r.hr.hi, r.hr.p] : r.hr && g.group === r.hr.vs ? ['reference', null, null, null] : [null, null, null, null])]),
  }
  return [curves, risk, summary]
}

const quote = (v: Cell, sep: string) => {
  const s = v == null ? '' : String(v)
  return sep === ',' && /[",\r\n]/.test(s) ? `"${s.replace(/"/g, '""')}"` : sep === '\t' ? s.replace(/[\t\r\n]+/g, ' ') : s
}
export const kmDelimited = (t: KmTable, sep: ',' | '\t') => [t.columns, ...t.rows].map((r) => r.map((v) => quote(v, sep)).join(sep)).join('\r\n') + '\r\n'

export function kmXlsx(tables: KmTable[]): Uint8Array {
  return buildXlsx(tables.map((t) => ({ name: t.name, columns: t.columns, rows: t.rows.map((r) => Object.fromEntries(t.columns.map((c, i) => [c, r[i] ?? '']))) })))
}
