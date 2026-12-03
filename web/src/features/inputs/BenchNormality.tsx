import { useEffect, useMemo, useRef, useState } from 'react'
import { api } from '../../api/client'
import { Plot } from '../../components/charts'
import { BusyBar, ErrorNote, Field, Note } from '../../components/ui'
import type { TestId } from './benchTests'
import { delimited, download, type Table } from './benchReports'
import { normalityDelimited, normalityMarkdown, normalityTables, normalityText, normalityXlsx, passMark as pass, pPrism, PRISM_TESTS, stars, statTxt, type NormResult } from './normalityReports'

export interface Recommendation { test: TestId; log: boolean }

/**
 * "Which test?": GraphPad Prism's normality tests for every group (and row), the equal-SD check, QQ plots,
 * and the test they point to, which the user can then run in Bench Data.
 */
export function BenchNormality({ text, fileName, swap = false, groupsBody, colors, auto, onUse, layout, helper = 'none', loading = '' }: {
  text: string; fileName: string; groupsBody: string | null;
  /** Compare the rows within each group instead (grouped tables). */
  swap?: boolean; colors: (g: string, i: number) => string; auto: boolean
  onUse: (r: Recommendation) => void
  /** The table layout chosen by the user; read from the table when not set. */
  layout?: 'column' | 'grouped'
  /** The normalisation the analysis applies: 'western' checks the log2 ratios to the loading row, as they are analysed. */
  helper?: string; loading?: string
}) {
  const [log, setLog] = useState(false)
  const [matched, setMatched] = useState(false)
  const [result, setResult] = useState<{ r: NormResult; key: string; data: string } | null>(null)
  const [busy, setBusy] = useState(false)
  const [err, setErr] = useState<unknown>(null)
  const [row, setRow] = useState(0)
  const western = helper === 'western' && !!loading
  // The normalising row belongs to the values tested, as the table does.
  const data = JSON.stringify([text, groupsBody, layout ?? '']) + (western ? JSON.stringify(loading) : '') + (swap ? ' swap' : '')
  const key = JSON.stringify([data, log, matched])
  const run = () => {
    const k = key, dt = data
    setBusy(true); setErr(null)
    api<NormResult>('/inputs/bench/normality', { body: { text, fileName, log, matched, ...(layout ? { layout } : {}), ...(swap ? { swap } : {}), ...(western ? { helper, loading } : {}), ...(groupsBody ? { groups: JSON.parse(groupsBody) } : {}) } })
      .then((r) => { setResult({ r, key: k, data: dt }); setRow(0) }).catch((e) => { setErr(e); setResult(null) }).finally(() => setBusy(false))
  }
  // Examples are tested straight away (once).
  const autoRan = useRef(false)
  useEffect(() => { if (auto && !autoRan.current) { autoRan.current = true; void Promise.resolve().then(run) } }, [auto]) // eslint-disable-line react-hooks/exhaustive-deps
  // Results belong to the table and groups they were run on; other options only mark them out of date.
  const res = result && result.data === data ? result.r : null
  const stale = !!result && !!res && result.key !== key
  const r = res?.rows[row]
  const qq = useMemo(() => {
    if (!r) return null
    const data = r.groups.flatMap((g, i) => {
      if (!g.qq) return []
      const { theoretical: x, sample: y } = g.qq
      const n = y.length, m = y.reduce((a, b) => a + b, 0) / n, sd = Math.sqrt(y.reduce((a, b) => a + (b - m) ** 2, 0) / (n - 1))
      const c = colors(g.group, i)
      return [
        { type: 'scatter', mode: 'markers', name: g.group, x, y, marker: { color: c, size: 8 }, hovertemplate: `${g.group}: %{y:.3g}<extra></extra>` },
        { type: 'scatter', mode: 'lines', name: `${g.group} (Gaussian)`, showlegend: false, x: [x[0], x[n - 1]], y: [m + sd * x[0], m + sd * x[n - 1]], line: { color: c, dash: 'dot', width: 1.5 }, hoverinfo: 'skip' },
      ]
    })
    return { data, layout: { xaxis: { title: { text: 'Expected (Gaussian quantile)' }, zeroline: false }, yaxis: { title: { text: res?.log ? 'Actual (log2)' : 'Actual' }, zeroline: false }, legend: { orientation: 'h', y: -0.2 } } }
  }, [r, res, colors])

  return (
    <div className="card stack-sm bench-normality">
      <h3 className="small">Normality: which test should I use?</h3>
      <div className="row wrap">
        <label className="check small"><input type="checkbox" checked={log || western} disabled={western} onChange={(e) => setLog(e.target.checked)} /> Test the log of the values (fold changes, ratios, concentrations)</label>
        <label className="check small" title="The same experiment, donor, blot or plate in every group"><input type="checkbox" checked={matched} onChange={(e) => setMatched(e.target.checked)} /> The samples are matched (the same experiment or donor in every group)</label>
        <button className="btn btn-primary btn-sm" disabled={busy} onClick={run}>{res ? 'Run again' : 'Run normality tests'}</button>
      </div>
      <p className="muted small">GraphPad Prism's normality tests for each group: D'Agostino–Pearson (n ≥ 8, the one Prism suggests), Anderson–Darling (n ≥ 8), Shapiro–Wilk and Kolmogorov–Smirnov. p ≥ 0.05 (✓): no evidence against a Gaussian distribution. Plus the equal-SD check and, for positive values, how likely a lognormal distribution is.</p>
      {western && <p className="muted small">The values tested are the ratios to {loading}, on a log2 scale, as in the analysis.</p>}
      {busy && <BusyBar label="Testing normality" expect={2} />}
      <ErrorNote error={err} />
      {stale && <Note kind="info">The options changed: press <strong>Run again</strong>.</Note>}
      {res && (
        <>
          <div className="note note-success stack-sm" role="status">
            <div><strong>Suggested test: {res.recommendation.label}{res.recommendation.log ? ', on a log2 scale' : ''}.</strong></div>
            {res.recommendation.why.map((w) => <div key={w} className="small">{w}</div>)}
            <div className="row"><button className="btn btn-primary btn-sm" onClick={() => onUse({ test: res.recommendation.test, log: res.recommendation.log || res.log })}>Analyse with this test</button>
              <span className="small muted">Opens Bench Data with this test; you can still pick another.</span></div>
          </div>
          {res.warnings.map((w) => <Note key={w} kind="warning">{w}</Note>)}
          {res.rows.map((rw) => (
            <div key={rw.target} className="table-scroll">
              {/* As GraphPad Prism: one column per group, the statistic, p-value and verdict of each test below. */}
              <table className="table compact norm-prism">
                <thead><tr><th>{res.rows.length > 1 ? rw.target : 'Test for normal distribution'}</th>{rw.groups.map((g) => <th key={g.group} className="num">{g.group}</th>)}</tr></thead>
                <tbody>
                  {PRISM_TESTS.flatMap((t) => {
                    const ks = t.key === 'ks'
                    return [
                      <tr key={`${t.key}-h`}><th colSpan={rw.groups.length + 1}>{t.name}</th></tr>,
                      <tr key={`${t.key}-s`}><td>{t.stat}</td>{rw.groups.map((g) => <td key={g.group} className="num">{statTxt(g.tests[t.key], ks)}</td>)}</tr>,
                      <tr key={`${t.key}-p`}><td>P value</td>{rw.groups.map((g) => <td key={g.group} className="num">{pPrism(g.tests[t.key].p, ks)}</td>)}</tr>,
                      <tr key={`${t.key}-ok`}><td>Passed normality test (alpha=0.05)?</td>{rw.groups.map((g) => { const p = g.tests[t.key].p; return <td key={g.group} className="num">{p == null ? '' : p > 0.05 ? 'Yes' : 'No'}</td> })}</tr>,
                      <tr key={`${t.key}-sum`}><td>P value summary</td>{rw.groups.map((g) => { const p = g.tests[t.key].p; return <td key={g.group} className="num">{p == null ? '' : stars(p)}</td> })}</tr>,
                    ]
                  })}
                  <tr><th>Number of values</th>{rw.groups.map((g) => <td key={g.group} className="num">{g.n}</td>)}</tr>
                  {!res.log && <tr><td>P(lognormal)</td>{rw.groups.map((g) => <td key={g.group} className="num">{g.lognormal == null ? '' : `${Math.round(g.lognormal * 100)}%`}</td>)}</tr>}
                  {rw.equalSD && <tr><td>Equal SDs ({rw.equalSD.name})</td><td colSpan={rw.groups.length}>p = {pPrism(rw.equalSD.p)}{pass(rw.equalSD.p)}</td></tr>}
                </tbody>
              </table>
            </div>
          ))}
          <NormalityExport res={res} />
          <p className="muted small">"Invalid input data": every value of the group is the same, so no distribution can be fitted (e.g. a control set to 100). The Kolmogorov–Smirnov p-value is shown as &gt;0.1000 above 0.1, as in Prism.</p>
          {qq && (
            <div className="stack-sm">
              <div className="row wrap">
                <strong className="small">QQ plot</strong>
                {res.rows.length > 1 && <Field label="Row"><select className="input input-sm" aria-label="QQ plot row" value={row} onChange={(e) => setRow(Number(e.target.value))}>
                  {res.rows.map((rw, i) => <option key={rw.target} value={i}>{rw.target}</option>)}</select></Field>}
                <span className="muted small">Points close to their dotted line look Gaussian; a curve or a lone far point does not.</span>
              </div>
              <Plot data={qq.data as never} layout={qq.layout as never} height={340} tools={false} exportName="flame_qq_plot" />
            </div>
          )}
        </>
      )}
    </div>
  )
}


/** "Copy as table" (tab-separated): one table as it is; several (All tables) each under its title, with a blank line between. */
export const normalityClipboard = (tables: Table[]) =>
  tables.length === 1 ? delimited(tables[0], '\t') : tables.map((t) => `${t.title.replace(/[\t\r\n]+/g, ' ')}\r\n${delimited(t, '\t')}`).join('\r\n')

/** Export the normality tables (as on screen) to Excel, CSV, TSV, text or Markdown, or copy them to paste into Excel or Prism. */
function NormalityExport({ res }: { res: NormResult }) {
  const tables = useMemo(() => normalityTables(res), [res])
  const [pick, setPick] = useState('all')
  const [copied, setCopied] = useState(false)
  const which = pick === 'all' || tables.some((t) => t.id === pick) ? pick : 'all'
  const chosen = which === 'all' ? tables : tables.filter((t) => t.id === which)
  // File names say which table: flame_normality.xlsx, flame_normality_FKBP5.csv, flame_normality_suggested_test.csv
  const slug = which === 'all' ? '' : `_${(chosen[0]?.title ?? which).replace(/^Normality(: )?/, '').replace(/[^\w.-]+/g, '_').replace(/^_+|_+$/g, '').slice(0, 40) || which}`
  const base = `flame_normality${slug}`
  const save = (f: 'xlsx' | 'csv' | 'tsv' | 'txt' | 'md') => {
    if (f === 'xlsx') download(normalityXlsx(chosen), `${base}.xlsx`, 'application/vnd.openxmlformats-officedocument.spreadsheetml.sheet')
    else if (f === 'csv' || f === 'tsv') {
      const out = normalityDelimited(chosen, f === 'csv' ? ',' : '\t')
      if (typeof out === 'string') download('\ufeff' + out, `${base}.${f}`, f === 'csv' ? 'text/csv;charset=utf-8' : 'text/tab-separated-values;charset=utf-8')
      else download(out, `${base}_${f}.zip`, 'application/zip')
    } else if (f === 'txt') download(normalityText(chosen), `${base}.txt`, 'text/plain;charset=utf-8')
    else download(normalityMarkdown(chosen), `${base}.md`, 'text/markdown;charset=utf-8')
  }
  const copy = async () => {
    if (!chosen.length) return
    try { await navigator.clipboard.writeText(normalityClipboard(chosen)); setCopied(true); setTimeout(() => setCopied(false), 1500) } catch { /* clipboard blocked */ }
  }
  return (
    <div className="row wrap bench-normality-export">
      <strong className="small">Export</strong>
      {tables.length > 2 && (
        <select className="input input-sm" aria-label="Normality table to export" value={which} onChange={(e) => setPick(e.target.value)}>
          <option value="all">All tables</option>
          {tables.map((t) => <option key={t.id} value={t.id}>{t.title}</option>)}
        </select>
      )}
      <span className="row wrap" role="group" aria-label="Normality export format">
        <button type="button" className="btn btn-secondary btn-sm" title="One sheet per table, plus the suggested test" onClick={() => save('xlsx')}>Excel</button>
        <button type="button" className="btn btn-secondary btn-sm" title={chosen.length > 1 ? 'Comma-separated: a zip with one file per table' : 'Comma-separated'} onClick={() => save('csv')}>CSV</button>
        <button type="button" className="btn btn-secondary btn-sm" title={chosen.length > 1 ? 'Tab-separated: a zip with one file per table' : 'Tab-separated'} onClick={() => save('tsv')}>TSV</button>
        <button type="button" className="btn btn-secondary btn-sm" title="Plain text with aligned tables" onClick={() => save('txt')}>TXT</button>
        <button type="button" className="btn btn-secondary btn-sm" title="Markdown tables (e.g. for an electronic lab notebook)" onClick={() => save('md')}>Markdown</button>
      </span>
      <button type="button" className="btn btn-ghost btn-sm" title={chosen.length > 1 ? `Copy all ${chosen.length} tables (tab-separated, each under its title) to paste into Excel, Prism or a lab notebook` : 'Copy the table (tab-separated) to paste into Excel, Prism or a lab notebook'}
        onClick={copy}>{copied ? (chosen.length > 1 ? `Copied ${chosen.length} tables` : 'Copied') : chosen.length > 1 ? `Copy as tables (${chosen.length})` : 'Copy as table'}</button>
      {copied && <span className="sr-only" role="status">{chosen.length > 1 ? `Copied ${chosen.length} tables` : 'Copied'}</span>}
    </div>
  )
}
