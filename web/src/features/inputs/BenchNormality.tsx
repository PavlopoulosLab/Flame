import { useEffect, useMemo, useRef, useState } from 'react'
import { api } from '../../api/client'
import { Plot } from '../../components/charts'
import { BusyBar, ErrorNote, Field, Note } from '../../components/ui'
import type { TestId } from './benchTests'

interface NormTest { stat: number | null; p: number | null; status: 'ok' | 'small' | 'invalid' }
interface GroupNorm {
  tests: { anderson: NormTest; dagostino: NormTest; shapiro: NormTest; ks: NormTest }
  group: string; n: number; shapiro: number | null; dagostino: number | null; anderson: number | null; ks: number | null
  lognormal: number | null; passed: boolean | null; qq: { theoretical: number[]; sample: number[] } | null
}
interface NormResult {
  groups: string[]; log: boolean; warnings: string[]
  rows: { target: string; groups: GroupNorm[]; equalSD?: { name: string; p: number } | null }[]
  recommendation: { test: TestId; log: boolean; label: string; why: string[] }
}
export interface Recommendation { test: TestId; log: boolean }

/** Prism's layout: 4 decimals, "<0.0001"; the Kolmogorov–Smirnov p-value is only known to be > 0.1 above that. */
const pPrism = (p: number | null, ks = false) => (p == null || !Number.isFinite(p) ? '' : p < 0.0001 ? '<0.0001' : ks && p > 0.1 ? '>0.1000' : p.toFixed(4))
const stars = (p: number) => (p < 0.0001 ? '****' : p < 0.001 ? '***' : p < 0.01 ? '**' : p < 0.05 ? '*' : 'ns')
const PRISM_TESTS: { key: 'anderson' | 'dagostino' | 'shapiro' | 'ks'; name: string; stat: string }[] = [
  { key: 'anderson', name: 'Anderson-Darling test', stat: 'A2*' }, { key: 'dagostino', name: "D'Agostino & Pearson test", stat: 'K2' },
  { key: 'shapiro', name: 'Shapiro-Wilk test', stat: 'W' }, { key: 'ks', name: 'Kolmogorov-Smirnov test', stat: 'KS distance' }]
const statTxt = (t: NormTest, ks: boolean) => t.status === 'invalid' && t.stat == null ? 'Invalid input data' : t.status === 'small' ? 'n too small' : t.stat == null ? '' : t.stat.toFixed(ks ? 3 : 4)
const pass = (p: number | null | undefined) => (p == null || !Number.isFinite(p) ? '' : p >= 0.05 ? ' ✓' : ' ✗')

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
