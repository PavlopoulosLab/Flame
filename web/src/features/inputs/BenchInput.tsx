import { TableTextArea } from '../../components/TableTextArea'
import { useEffect, useMemo, useRef, useState } from 'react'
import { api, API_BASE } from '../../api/client'
import type { AnalyteList } from '../../api/types'
import { Plot } from '../../components/charts'
import { BusyBar, CopyButton, ErrorNote, Field, FileDrop, Modal, Note, Segmented } from '../../components/ui'
import { roleColors, usePaletteMode } from '../../lib/palette'
import { PaletteSelect } from '../../components/PaletteSelect'
import { benchFigure, DEFAULT_PLOT, figWidths, withChartText, type PlotOpts, wrapNote } from './benchPlot'
import { useChartText } from '../../lib/chartText'
import { PairPicker, PlotControls } from './BenchPlotControls'
import { BenchTestControls } from './BenchTestControls'
import { BenchNormality, type Recommendation } from './BenchNormality'
import { BenchExport, TableView } from './BenchExport'
import { DEFAULT_STAT, resolvePosthoc, validTest, type StatOpts } from './benchTests'
import { SampleGroupPicker, SaveList } from './InputModal'
import { plural } from '../../lib/format'

type Helper = 'none' | 'qpcr' | 'western' | 'facs'
interface Comparison { a: string; b: string; diff: number; lo: number | null; hi: number | null; p: number; stars: string; fold?: number; pRaw?: number
  /** Test details (pooled-error and Welch-type multiple comparisons): group means and n, SE of the difference, statistic, DF. */
  m1?: number; m2?: number; n1?: number; n2?: number; se?: number; stat?: number; df?: number; statName?: 'q' | 't' }
interface Target {
  target: string; error?: string; notes?: string[]
  values: { group: string; sample: string; pair: number; value: number }[]
  summary: { group: string; n: number; mean: number; sd: number | null; sem: number | null }[]
  omnibus?: { name: string; p: number; pAcross?: number; detail?: string }
  assumptions?: { normality: { group: string; n: number; p: number | null }[]; equalSD?: { name: string; p: number } | null }
  posthoc?: string | null
  comparisons?: Comparison[]
}
interface Result {
  layout: 'column' | 'grouped'; helper: Helper; groups: string[]; control: string; paired: boolean; allPairs?: boolean; logScale: boolean; shownAs: string
  test?: string; posthoc?: string | null; across?: 'holm' | 'bh' | 'none'; hypothetical?: number; anova2?: { effect: string; F: number; df1: number; df2: number; p: number }[] | null
  targets: Target[]; sentence: string; methods: string; warnings: string[]; rowNames: string[]
  /** Grouped tables: the sample columns and the group of each ('' = not used). */
  samples?: string[]; sampleGroups?: string[]; customGroups?: boolean
  /** The rows were compared within each group (swap the comparison). */
  swapped?: boolean
  /** The column names give no usable groups: the user has to group the samples first. */
  needsGroups?: boolean
}
/** Sample groups set by the user: group names, and each sample column's group index (-1 = not used). */
interface GroupSetup { names: string[]; assign: Record<string, number>; /** Colour picked per group; empty = from the palette. */ colors?: string[] }
/** Step 1 (/inputs/bench/samples): the table's sample columns and the groups guessed from their names. */
interface Parsed { layout: 'column' | 'grouped'; samples: string[]; guess: string[]; rowNames: string[]; maxGroups: number }
/** Groups guessed from the column names; two empty groups when the names give none. */
const setupFrom = (p: Parsed): GroupSetup => {
  const found = [...new Set(p.guess.filter(Boolean))]
  const names = found.length ? found : ['Group A', 'Group B']
  return { names, assign: Object.fromEntries(p.samples.map((smp, i) => [smp, names.indexOf(p.guess[i] ?? '')])) }
}
/** The table read again with the same layout and sample columns (e.g. one value corrected): the user's groups are kept. */
export const keepGroupSetup = (prev: Parsed | null, p: Parsed) => !!prev && prev.layout === p.layout && JSON.stringify(prev.samples) === JSON.stringify(p.samples)
/** The comparison to save: the one picked while it is still offered, else the first (the labels change with the control). */
export const benchCompOf = (comps: string[], picked: string | undefined) => (picked !== undefined && comps.includes(picked) ? picked : comps[0])
/** The test sent: 'auto' stays 'auto', so the server picks it for the groups it finds (an empty column is dropped there). */
export const benchTestArgs = (st: StatOpts, k: number) => ({ test: st.test, posthoc: resolvePosthoc(st, k) ?? 'auto' })
/** Test details: the post-hoc adjusted p, which follows from the row's own statistic and DF, and (several rows, Holm / BH)
 *  the p corrected across rows. bench_analyse keeps the post-hoc p in pRaw when it overwrites p with the across-rows value. */
export const benchDetailP = (c: { p: number; pRaw?: number }) => ({ post: c.pRaw ?? c.p, across: c.pRaw != null ? c.p : null })
/** The statistic's name in Test details, from the comparisons themselves (q for Tukey and Games–Howell, t for the others). */
export const benchStatNames = (cs: { stat?: number; statName?: 'q' | 't' }[]) => {
  const s = [...new Set(cs.filter((c) => c.stat != null).map((c) => c.statName ?? 't'))]
  return s.length ? s.join(' / ') : 't'
}
/** P value summary as stars. */
export const pStars = (p: number) => (p < 0.0001 ? '****' : p < 0.001 ? '***' : p < 0.01 ? '**' : p < 0.05 ? '*' : 'ns')
/** Stacked bars need two or more tested rows (not the reference genes or the normalising row). */
export const benchCanStack = (rowNames: string[], helper: string, refs: string[], loading: string) =>
  rowNames.filter((r) => !(helper === 'qpcr' && refs.includes(r)) && r !== loading).length > 1

type Analysis = 'generic' | 'ddct'
/** Example experiments: each loads its table and the settings that suit it. */
// The control when none is chosen: a group named like one (control, vehicle, untreated, WT, DMSO...), else the first (as in R).
const CONTROL_RE = /^(control|ctrl|ctl|con|vehicle|veh|untreated|untr|unstim|mock|wt|wild[ _-]?type|dmso|pbs|saline|naive|baseline|nt|non[ _-]?target|scr|scramble|sh[ _-]?(ctrl|scr|nt)|si[ _-]?(ctrl|scr|nt)|neg|negative)\b/i
/** A short list of names for a sentence: "NKT1, NKT2, NKT17" or "A, B, C… (8)". */
const listNames = (xs: string[]) => (xs.length <= 4 ? xs.join(', ') : `${xs.slice(0, 3).join(', ')}… (${xs.length})`)
const defaultControl = (groups: string[]) => groups.find((g) => CONTROL_RE.test(g)) ?? groups[0] ?? ''

const EXAMPLES: { kind: string; analysis: Analysis; label: string; what: string; refs?: string[]; loading?: string; log?: boolean; stat?: Partial<StatOpts>; plot?: Partial<PlotOpts> }[] = [
  { kind: 'bench_qpcr_fold', analysis: 'generic', label: 'qPCR: glucocorticoid target genes in airway cells, fold changes from Excel (dexamethasone ± RU486)', log: true, stat: { test: 'rm_anova' },
    what: '2^−ΔΔCt fold changes already calculated per sample; tested on a log2 scale, paired by experiment.', plot: { kind: 'bar' } },
  { kind: 'bench_western', analysis: 'generic', label: 'Western blot: AKT phosphorylation and apoptosis after a drug ± PI3K inhibitor', loading: 'ACTB',
    what: 'Raw band intensities (e.g. from ImageJ), normalised here to the β-actin row (optional step).', plot: { kind: 'bar' } },
  { kind: 'bench_facs', analysis: 'generic', label: 'Flow cytometry: cell-cycle arrest in G2/M after nocodazole',
    what: '% of cells in G0/G1, S and G2/M, shown as stacked bars.', plot: { kind: 'stacked' } },
  { kind: 'bench_nkt', analysis: 'generic', label: 'Flow cytometry: NKT populations in WT and KO mice',
    what: 'As loaded, each subset is compared between WT and KO. Turn on "Swap the comparison" to compare NKT1, NKT2 and NKT17 with each other within WT and within KO.', plot: { kind: 'dots' } },
  { kind: 'bench_viability', analysis: 'generic', label: 'MTT assay: cancer cell viability across cisplatin doses',
    what: 'Viability (% of vehicle) at 4 doses, each dose against the vehicle (Dunnett).', plot: { kind: 'bar' } },
  { kind: 'bench_elisa', analysis: 'generic', label: 'ELISA: cytokines secreted by macrophages after LPS ± dexamethasone', log: true,
    what: 'IL-6, TNF and IL-1β in pg/mL, tested as log2 ratios, on a log axis.', plot: { kind: 'dots', logY: true } },
  { kind: 'bench_luciferase', analysis: 'generic', label: 'Luciferase reporter: NF-κB activity after TNF ± IKK inhibitor', loading: 'Renilla luciferase (control)',
    what: 'Firefly reporter, normalised here to the Renilla row (dual-luciferase).', plot: { kind: 'bar' } },
  { kind: 'bench_qpcr', analysis: 'ddct', label: 'qPCR: glucocorticoid target genes in airway cells, raw Ct values (dexamethasone ± RU486)', refs: ['GAPDH', 'ACTB'], stat: { test: 'rm_anova' },
    what: 'Ct values of 6 genes and 2 reference genes → ΔCt → ΔΔCt → fold change, paired by experiment (repeated-measures ANOVA).', plot: { kind: 'bar' } },
]
/** The normalising row of an example ('' = none). */
export const benchExampleLoading = (kind: string) => EXAMPLES.find((x) => x.kind === kind)?.loading ?? ''
/** The normalising row kept by 'Analyse with this test': the one the normality step checked ('' = none). */
export const benchKeepLoading = (helper: string, loading: string) => (helper === 'western' ? loading : '')
const REF_GENES = ['GAPDH', 'ACTB', 'B2M', 'HPRT1', 'RPLP0', 'TBP', '18S', 'RN18S1', 'PPIA', 'YWHAZ', 'UBC', 'GUSB', 'TUBB', 'Gapdh', 'Actb']
const PHASES = /^(G0\/G1|G1|S|G2\/M|G2|M|sub-?G1)$/i
const fmtP = (p: number | null | undefined) => (p == null || !Number.isFinite(p) ? '' : p < 0.0001 ? p.toExponential(1) : p < 0.01 ? p.toPrecision(2) : p.toFixed(3))
const num = (x: number | null | undefined, d = 2) => (x == null || !Number.isFinite(x) ? '' : x.toFixed(d))

/**
 * Bench Data: paste a small table (qPCR Ct, band intensities, FACS percentages or any measurements
 * per group), get a sensible test and a clean figure, and send the genes to Flame. A quick, generic
 * tool, not a replacement for dedicated statistics or analysis software.
 */
export function BenchInput({ title, example, onClose, onCreated }: { title: string; example?: boolean; onClose: () => void; onCreated: (l: AnalyteList) => void }) {
  const [text, setText] = useState('')
  const [fileName, setFileName] = useState('')
  const [source, setSource] = useState<string | null>(null)
  const [helper, setHelper] = useState<Helper>('none')
  const [refs, setRefs] = useState<string[]>([])
  const [loading, setLoading] = useState('')
  const [log, setLog] = useState(false)
  const [control, setControl] = useState('')
  const [stat, setStat] = useState<StatOpts>(DEFAULT_STAT)
  // Which tool: "which test?" (normality), the Bench Data analysis, or qPCR ΔΔCt (helper 'qpcr').
  const [mode, setMode] = useState<'normality' | 'generic' | 'ddct'>(example ? 'generic' : 'normality')
  const [err, setErr] = useState<unknown>(null)
  const [busy, setBusy] = useState(false)
  const [res, setRes] = useState<Result | null>(null)
  const [plot, setPlot] = useState<PlotOpts>(DEFAULT_PLOT)
  const [exampleKind, setExampleKind] = useState('')
  const [organism, setOrganism] = useState(9606)
  // Step 1 -> 2: the sample columns, read as soon as a table is pasted or uploaded.
  const [parsed, setParsed] = useState<Parsed | null>(null)
  // The table layout: read from the table ('auto'), or chosen by the user when the guess is wrong.
  const [layoutPick, setLayoutPick] = useState<'auto' | Parsed['layout']>('auto')
  // Step 2: which samples form each group (grouped tables). Step 3 starts once the user confirms.
  const [groupSetup, setGroupSetup] = useState<GroupSetup | null>(null)
  const [confirmed, setConfirmed] = useState(false)
  // Swap the comparison (grouped tables, values ready): compare the rows (e.g. NKT1, NKT2, NKT17) within each group
  // (WT, KO) instead of the groups within each row. The groups are still set on the samples, as usual.
  const [swap, setSwap] = useState(false)
  const grouped = parsed?.layout === 'grouped'
  const groupNamesOk = !groupSetup || (groupSetup.names.every((n) => n.trim()) && new Set(groupSetup.names.map((n) => n.trim())).size === groupSetup.names.length)
  const groupSizes = groupSetup ? groupSetup.names.map((_, i) => Object.values(groupSetup.assign).filter((g) => g === i).length) : []
  const groupsReady = !grouped || (!!groupSetup && groupNamesOk && groupSizes.filter((n) => n > 0).length >= 2)
  const groupsBody = useMemo(() => (!grouped || !groupSetup || !groupNamesOk ? null : JSON.stringify(Object.fromEntries(groupSetup.names.map((n, i) => [n.trim(),
    Object.keys(groupSetup.assign).filter((smp) => groupSetup.assign[smp] === i)]).filter(([, m]) => (m as string[]).length)))), [grouped, groupSetup, groupNamesOk])
  // Groups as they will be tested (grouped tables: the editor's groups with samples; column tables: the columns).
  const groupNames = useMemo(() => (grouped && groupSetup ? groupSetup.names.map((n) => n.trim()).filter((_, i) => groupSizes[i] > 0)
    : [...new Set(parsed?.guess ?? [])]), [grouped, groupSetup, parsed, groupSizes.join(',')]) // eslint-disable-line react-hooks/exhaustive-deps
  const swapRows = useMemo(() => parsed?.rowNames ?? [], [parsed])
  const canSwap = grouped && helper === 'none' && swapRows.length >= 2 && swapRows.length <= (parsed?.maxGroups ?? 24)
  const swapOn = swap && canSwap
  // The groups tested: the rows when swapped.
  const testGroups = swapOn ? swapRows : groupNames
  const effControl = testGroups.includes(control) ? control : defaultControl(testGroups)
  // Stacked bars stop being offered (e.g. reference genes ticked): draw bars, as the menu then shows. Run when the
  // table or the tested rows change, not when the chart changes (an example sets it before its table is read).
  const canStack = !!parsed && !swapOn && benchCanStack(parsed.rowNames, helper, refs, loading)
  useEffect(() => { if (parsed && !canStack) setPlot((p) => (p.kind === 'stacked' ? { ...p, kind: 'bar' } : p)) }, [parsed, canStack])
  // Rows that are tested: all but the reference genes (ΔΔCt) or the row everything is normalised to.
  const testRows = swapOn ? groupSizes.filter((n) => n > 0).length : (parsed?.rowNames ?? []).filter((r) => !(helper === 'qpcr' && refs.includes(r)) && !(helper === 'western' && r === loading)).length || (parsed?.layout === 'column' ? 1 : 0)

  // The options as set; the tests and the figure follow them automatically (see "applied" below).
  const pmode = usePaletteMode()
  const palette = useMemo(() => roleColors(pmode).series, [pmode])
  const groupColors = useMemo(() => (groupSetup ? groupSetup.names.map((_, i) => groupSetup.colors?.[i] || palette[i % palette.length]) : palette), [groupSetup, palette])
  const draft = useMemo(() => ({
    helper, refs, loading, log, control: effControl, stat, groupsBody, plot, layout: layoutPick,
    order: swapOn ? swapRows : grouped && groupSetup ? groupSetup.names.map((n) => n.trim()) : groupNames,
    k: testGroups.length, rows: testRows, swap: swapOn,
    colors: swapOn ? palette : groupColors,
  }), [helper, refs, loading, log, effControl, stat, groupsBody, plot, layoutPick, grouped, groupSetup, groupNames, groupColors, testRows, swapOn, swapRows, testGroups, palette])
  type Applied = typeof draft
  const [applied, setApplied] = useState<Applied | null>(null)
  const optionsReady = mode !== 'normality' && !!parsed && confirmed && groupsReady && groupNames.length >= 2 && testGroups.length >= 2
    && !(helper === 'qpcr' && !refs.length) && !(helper === 'western' && !loading)
  // Every change applies itself shortly after (typing in a box does not test at each key). While an option is
  // missing there is no figure at all, rather than an old one that no longer matches the options.
  useEffect(() => {
    const t = setTimeout(() => setApplied(optionsReady ? draft : null), optionsReady ? 350 : 0)
    return () => clearTimeout(t)
  }, [optionsReady, draft])

  // Your own table after an example: drop the settings that came with the example (log scale, normalising
  // row, test, chart), keeping the analysis (generic / ΔΔCt) and the plot style.
  const ownTable = () => {
    if (source) { setLog(false); setLoading(''); if (helper === 'western') setHelper('none'); setStat(DEFAULT_STAT); setRefs([]); setPlot((p) => ({ ...p, kind: 'bar', logY: false })) }
    setSource(null); setExampleKind('')
  }
  // "Analyse with this test" from the normality step: the Bench Data analysis, with that test, drawn at once.
  // It keeps the normalising row the normality step checked (an example's western or luciferase row).
  const useRecommendation = (r: Recommendation) => {
    const keep = benchKeepLoading(helper, loading)
    setMode('generic'); setHelper(keep ? 'western' : 'none'); setLoading(keep); setLog(r.log); setStat({ ...DEFAULT_STAT, test: r.test }); setApplied(null)
  }
  const loadExample = async (ex: (typeof EXAMPLES)[number]) => {
    try {
      const r = await api<{ text: string; fileName: string; source: string }>(`/inputs/examples/${ex.kind}`)
      setRes(null); setApplied(null); setControl(''); setLayoutPick('auto'); setSwap(false); setHelper(ex.analysis === 'ddct' ? 'qpcr' : ex.loading ? 'western' : 'none'); setRefs(ex.refs ?? []); setLoading(ex.loading ?? ''); setStat({ ...DEFAULT_STAT, ...ex.stat })
      setLog(!!ex.log); setFileName(r.fileName); setSource(r.source); setText(r.text); setExampleKind(ex.kind)
      setMode((m) => (m === 'normality' ? m : ex.analysis))
      setPlot((p) => ({ ...p, kind: 'bar', logY: false, ...ex.plot }))
    } catch (e) { setErr(e) }
  }
  useEffect(() => { if (example) loadExample(EXAMPLES[0]) // eslint-disable-next-line react-hooks/exhaustive-deps
  }, [])

  // Step 1: read the sample columns of a new table (no statistics yet). An edited value keeps the groups (see keepGroupSetup).
  const prevParsed = useRef<Parsed | null>(null)
  useEffect(() => {
    setParsed(null); setRes(null); setApplied(null)
    if (!text.trim()) { prevParsed.current = null; setGroupSetup(null); setConfirmed(false); return }
    const t = setTimeout(() => {
      setBusy(true); setErr(null)
      api<Parsed>('/inputs/bench/samples', { body: { text, fileName, ...(layoutPick !== 'auto' ? { layout: layoutPick } : {}) } })
        .then((p) => {
          const keep = keepGroupSetup(prevParsed.current, p)
          prevParsed.current = p
          setParsed(p)
          if (keep) setGroupSetup((cur) => cur ?? (p.layout === 'grouped' ? setupFrom(p) : null))
          else {
            setGroupSetup(p.layout === 'grouped' ? setupFrom(p) : null)
            setConfirmed(p.layout === 'column' || !!source)            // column tables: each column is a group; examples are ready
          }
          // Own tables: never switch the analysis; only pre-tick reference genes (ΔΔCt) or suggest stacked bars (cell-cycle phases).
          if (!source && p.layout === 'grouped') {
            if (helper === 'qpcr' && !refs.length) setRefs(p.rowNames.filter((r) => REF_GENES.includes(r)))
            if (helper !== 'qpcr' && p.rowNames.some((r) => PHASES.test(r)) && p.rowNames.length <= 5) setPlot((x) => ({ ...x, kind: 'stacked' }))
          }
        })
        .catch((e) => setErr(e))
        .finally(() => setBusy(false))
    }, 250)
    return () => clearTimeout(t)
    // eslint-disable-next-line react-hooks/exhaustive-deps
  }, [text, fileName, layoutPick])

  // Step 3: the tests, run with the applied options (plot-only changes redraw without testing again).
  const testKey = applied ? JSON.stringify({ ...applied, plot: undefined, colors: undefined, order: undefined }) : ''
  useEffect(() => {
    if (!applied || !parsed) { setRes(null); return }
    const a = applied
    setBusy(true); setErr(null)
    const k = a.k
    // Only a test offered now (as the menu shows it): a hidden, stale choice is sent as 'auto'.
    const st = { ...a.stat, test: validTest(a.stat.test, k, a.rows, a.helper === 'none' && !a.log) }
    const ta = benchTestArgs(st, k)
    api<Result>('/inputs/bench/analyse', { body: { text, fileName, ...(a.layout !== 'auto' ? { layout: a.layout } : {}), ...(a.swap ? { swap: true } : {}), helper: a.helper, refs: a.refs, loading: a.loading, control: a.control || null, log: a.log,
      test: ta.test, posthoc: ta.posthoc, allPairs: a.stat.compare === 'all', across: a.stat.across,
      ...(a.stat.hypo.trim() !== '' ? { hypothetical: Number(a.stat.hypo) } : {}), ...(a.groupsBody ? { groups: JSON.parse(a.groupsBody) } : {}) } })
      .then(setRes)
      .catch((e) => { setErr(e); setRes(null) })
      .finally(() => setBusy(false))
    // eslint-disable-next-line react-hooks/exhaustive-deps
  }, [testKey])

  // The figure: applied plot options, the editor's group order and colours (the tests put the control first).
  const colorOf = (g: string, i: number) => {
    const at = applied ? applied.order.indexOf(g) : -1
    return at >= 0 ? applied!.colors[at % applied!.colors.length] : palette[i % palette.length]
  }
  const plotGroups = useMemo(() => (!res ? [] : applied ? [...res.groups].sort((a, b) => applied.order.indexOf(a) - applied.order.indexOf(b)) : res.groups), [res, applied])
  // Stacked bars that add up to ~100 in every group (e.g. cell-cycle phases) are percentages.
  // One gene / readout at a time ('' = all): the figure, the tables and the exports follow it.
  const [focus, setFocus] = useState('')
  const focusOk = !!res && res.targets.some((t) => t.target === focus)
  const shown = useMemo(() => (res && focusOk ? { ...res, targets: res.targets.filter((t) => t.target === focus) } : res), [res, focus, focusOk])
  const sumsTo100 = !!res && res.groups.every((g) => Math.abs(res.targets.reduce((a, t) => a + (t.summary.find((x) => x.group === g)?.mean ?? 0), 0) - 100) < 5)
  const defaultYTitle = !res || !applied ? '' : res.logScale ? `Fold change vs ${res.control}` : applied.helper === 'western' ? `Ratio to ${applied.loading}` : applied.plot.kind === 'stacked' && sumsTo100 ? 'Percentage' : 'Value'
  const chartText = useChartText()
  const figure = useMemo(() => (shown && applied ? benchFigure({ ...shown, groups: plotGroups }, withChartText(applied.plot, chartText), colorOf, defaultYTitle) : null),
    [shown, plotGroups, applied, defaultYTitle, chartText]) // eslint-disable-line react-hooks/exhaustive-deps
  const smallViolin = !!shown && applied?.plot.kind === 'violin' && shown.targets.some((t) => t.summary.some((x) => x.n > 0 && x.n < 5))
  const tested = shown?.targets.filter((t) => t.comparisons?.length) ?? []
  // The comparisons that can be switched on or off in the figure (the same pair in several rows counts once; stars: the smallest p).
  const plotPairs = (() => {
    const m = new Map<string, { key: string; label: string; stars: string; p: number }>()
    for (const t of tested) for (const c of t.comparisons!) {
      const key = `${c.a} vs ${c.b}`, old = m.get(key)
      if (!old || c.p < old.p) m.set(key, { key, label: c.b === 'value' ? `${c.a} vs ${res?.hypothetical ?? 'value'}` : key, stars: c.stars, p: c.p })
    }
    return [...m.values()]
  })()
  const acrossCol = tested.some((t) => t.omnibus?.pAcross != null || t.comparisons!.some((c) => c.pRaw != null))
  const acrossLabel = res?.across === 'bh' ? 'q (BH FDR, all rows)' : 'p (Holm, all rows)'
  const statNames = benchStatNames(tested.flatMap((t) => t.comparisons!))
  const genesLike = !!res && res.layout === 'grouped' && res.helper !== 'facs' && !res.swapped

  return (
    <Modal title={title} size="xl" onClose={onClose}
      subtitle="Statistics and figures for small lab experiments (qPCR, ELISA, westerns, viability, reporter assays, flow cytometry): upload a table with samples in columns and genes or readouts in rows, group the samples, choose the test and the plot.">
      <div className="stack">
        <Segmented label="Analysis" value={mode}
          onChange={(v) => {
            setMode(v); setApplied(null)
            if (v === 'ddct') { setExampleKind(''); setHelper('qpcr'); setLog(false); setLoading(''); if (!refs.length && parsed) setRefs(parsed.rowNames.filter((r) => REF_GENES.includes(r))) }
            else if (helper === 'qpcr') { setExampleKind(''); setHelper('none') }
          }}
          options={[{ value: 'normality', label: 'Which test? (normality)' }, { value: 'generic', label: 'Bench Data (values ready)' }, { value: 'ddct', label: 'qPCR ΔΔCt (raw Ct values)' }]} />
        <p className="muted small">{mode === 'normality'
          ? 'Not sure which test to use? Upload your values and group the samples: normality tests (D\'Agostino–Pearson, Anderson–Darling, Shapiro–Wilk, Kolmogorov–Smirnov) and an equal-SD check suggest a t test, ANOVA or non-parametric test, which you can then run here.'
          : mode === 'ddct'
            ? 'Raw Ct values, genes in rows and samples in columns, including one or more reference genes: Flame computes ΔCt, ΔΔCt and the fold changes (2^−ΔΔCt).'
            : 'Values you already have, e.g. processed in Excel: fold changes (including qPCR 2^−ΔΔCt), normalised band intensities, % viability, pg/mL, reporter ratios, % of cells. Samples in columns, genes or readouts in rows. Normalising to a row is optional.'}</p>
        <div className="row wrap">
          <FileDrop accept=".txt,.csv,.tsv,.tab" onText={(t, n) => { ownTable(); setRes(null); setControl(''); setLayoutPick('auto'); setSwap(false); setText(t); setFileName(n) }} />
          <Field label="Or try an example experiment">
            <select className="input input-sm" aria-label="Example experiment" value={exampleKind} style={{ maxWidth: 560 }}
              onChange={(e) => { const ex = EXAMPLES.find((x) => x.kind === e.target.value); if (ex) loadExample(ex) }}>
              <option value="">Choose an experiment…</option>
              {EXAMPLES.filter((ex) => ex.analysis === (mode === 'ddct' ? 'ddct' : 'generic')).map((ex) => <option key={ex.kind} value={ex.kind}>{ex.label}</option>)}
            </select>
          </Field>
        </div>
        <TableTextArea rows={5} value={text} ariaLabel="Table"
          placeholder={helper === 'qpcr'
            ? 'Raw Ct values: genes in rows (with a reference gene), one column per sample:\nGene\tControl 1\tControl 2\tDex 1\tDex 2\nGAPDH\t18.1\t18.3\t18.2\t18.0\nFKBP5\t27.1\t27.4\t23.6\t23.4'
            : 'Values ready to compare: genes or readouts in rows, one column per sample:\nGene\tControl 1\tControl 2\tDex 1\tDex 2\nFKBP5\t1.00\t0.95\t11.7\t12.6\nIL6\t1.00\t0.96\t0.31\t0.33\n\nOr one column per group, one row per replicate:\nVehicle\tCisplatin\n100\t49.8\n96.8\t45.2'}
          onChange={(t) => { ownTable(); setText(t); setFileName('') }} />
        {source && (() => { const ex = EXAMPLES.find((x) => x.kind === exampleKind); return (
          <p className="example-source"><strong>Example data:</strong> {source}{ex ? <> <em>{ex.what}</em></> : null}{' '}
            {ex && <a href={`${API_BASE}/inputs/examples/${ex.kind}/file`} download>Download the table</a>} to see the layout.</p>
        ) })()}
        {parsed && (
          <ol className="progress-steps" aria-label="Steps">
            <li className="done"><span>1</span> Table: {plural(parsed.samples.length, grouped ? 'sample' : 'group')}{grouped ? `, ${plural(parsed.rowNames.length, 'row')}` : ''}</li>
            <li className={!grouped || confirmed ? 'done' : 'current'}><span>2</span> {grouped ? 'Group the samples' : 'Groups: one per column'}</li>
            <li className={confirmed ? 'current' : ''}><span>3</span> Tests and figure</li>
          </ol>
        )}
        {parsed && (
          <div className="row wrap">
            <Segmented label="Table layout" value={parsed.layout} onChange={(v) => setLayoutPick(v)}
              options={[{ value: 'grouped', label: 'Grouped: genes in rows' }, { value: 'column', label: 'Column: one column per group' }]} />
            <span className="muted small">{layoutPick === 'auto' ? 'Read from the table. Change it if it is wrong, e.g. gene IDs in the first column.' : 'Chosen by you.'}</span>
          </div>
        )}
        {grouped && groupSetup && parsed && (
          <BenchGroups samples={parsed.samples} setup={groupSetup} setSetup={setGroupSetup} initial={setupFrom(parsed)} maxGroups={parsed.maxGroups}
            helper={helper} colors={groupColors} palette={palette} />
        )}
        {grouped && !groupNamesOk && <Note kind="warning">Give each group a different, non-empty name.</Note>}
        {grouped && groupNamesOk && !groupsReady && <Note kind="info">Put samples in at least two groups.</Note>}
        {grouped && groupsReady && groupSizes.some((n) => n === 1) && <Note kind="info">A group with one sample has no spread: put 2 or more samples in each group to test it.</Note>}
        {grouped && !confirmed && (
          <div className="row">
            <button className="btn btn-primary" disabled={!groupsReady} onClick={() => setConfirmed(true)}>
              {mode === 'normality' ? 'Next: check normality' : 'Next: test and plot options'} ({plural(groupSizes.filter((n) => n > 0).length, 'group')})</button>
            <span className="muted small">You can still change the groups afterwards.</span>
          </div>
        )}
        {parsed && confirmed && grouped && (
          <div className="bench-swap row wrap">
            <label className={`switch${canSwap ? '' : ' disabled'}`}>
              <input type="checkbox" role="switch" checked={swapOn} disabled={!canSwap} aria-label="Swap the comparison"
                onChange={(e) => { setSwap(e.target.checked); setControl(''); setApplied(null) }} />
              <span className="switch-track" aria-hidden="true"><span className="switch-thumb" /></span>
              <span className="small"><strong>Swap the comparison</strong></span>
            </label>
            <span className="small muted">{!canSwap
              ? (helper !== 'none' ? 'Not with a reference gene or a normalising row.' : 'Needs at least two rows to compare.')
              : swapOn
                ? <>Comparing the rows ({listNames(swapRows)}) within each group ({listNames(groupNames)}).</>
                : <>Comparing the groups ({listNames(groupNames)}) within each row ({listNames(swapRows)}). Switch to compare the rows with each other.</>}</span>
          </div>
        )}
        {parsed && confirmed && mode === 'normality' && (
          <BenchNormality text={text} fileName={fileName} swap={swapOn} groupsBody={groupsBody} auto={!!source} layout={layoutPick === 'auto' ? undefined : layoutPick} helper={helper} loading={loading} colors={(g, i) => {
            const at = groupSetup ? groupSetup.names.map((n) => n.trim()).indexOf(g) : -1
            return at >= 0 ? groupColors[at] : palette[i % palette.length]
          }} onUse={useRecommendation} />
        )}
        {parsed && confirmed && mode !== 'normality' && (
          <div className="card stack-sm bench-setup">
          <h3 className="bench-section-title">Test</h3>
          <div className="row wrap bench-options">
            {helper === 'qpcr' ? (
              <Field label="Reference gene(s)">
                <div className="row wrap">{parsed.rowNames.map((r) => (
                  <label key={r} className="check small"><input type="checkbox" checked={refs.includes(r)}
                    onChange={(e) => setRefs((cur) => (e.target.checked ? [...cur, r] : cur.filter((x) => x !== r)))} /> {r}</label>
                ))}</div>
              </Field>
            ) : (
              <>
                <Field label="Normalise to a row (optional)">
                  <select className="input input-sm" value={helper === 'western' ? loading : ''} disabled={!grouped}
                    onChange={(e) => { const r = e.target.value; setLoading(r); setHelper(r ? 'western' : 'none') }}>
                    <option value="">No: values are ready</option>
                    {parsed.rowNames.map((r) => <option key={r} value={r}>{r}</option>)}
                  </select>
                </Field>
                <label className="check small align-end" title="Fold changes and ratios are compared on a log2 scale, so that 2× up and 2× down are equally far from 1">
                  <input type="checkbox" checked={helper === 'western' || log} disabled={helper === 'western'} onChange={(e) => setLog(e.target.checked)} /> Values are ratios or fold changes: test on log2 scale</label>
              </>
            )}
            <Field label="Control group">
              <select className="input input-sm" aria-label="Control group" value={effControl} onChange={(e) => setControl(e.target.value)}>
                {testGroups.map((g) => <option key={g}>{g}</option>)}
              </select>
            </Field>
          </div>
          <BenchTestControls s={stat} set={setStat} k={groupNames.length} rows={testRows}
            canRatio={helper === 'none' && !log} foldScale={helper !== 'none' || log} autoHypo={res?.test?.startsWith('one_sample') && stat.hypo.trim() === '' ? res.hypothetical ?? null : null} />
          {helper === 'qpcr' && !refs.length && <Note kind="info">Tick the reference gene(s) to compute ΔΔCt.</Note>}
          {helper === 'qpcr' && !grouped && <Note kind="warning">ΔΔCt needs genes in rows (including a reference gene) and samples in columns.</Note>}
          <h3 className="bench-section-title bench-section-plot">Plot</h3>
          <PlotControls o={plot} set={setPlot} hasComparisons canStack={canStack}
            colours={<PaletteSelect />} coloursHint={grouped ? 'or one per group in the group editor above' : undefined} />
          {!optionsReady && confirmed && <Note kind="info">{!groupsReady || groupNames.length < 2 ? 'Put samples in at least two groups to get the tests and the figure.' : 'Complete the options above: the tests and the figure appear as soon as they are set.'}</Note>}
          {optionsReady && <p className="muted small">The tests and the figure update as you change any option.</p>}
          </div>
        )}
        {busy && <BusyBar label={applied ? 'Testing and drawing' : 'Reading the table'} expect={2} />}
        <ErrorNote error={err} />
        {res && !res.needsGroups && (
          <>
            <p className="bench-sentence"><strong>Test:</strong> {res.sentence}</p>
            {res.warnings.map((w) => <Note key={w} kind="warning">{w}</Note>)}
            {res.targets.length > 1 && (
              <div className="bench-genes-pick row wrap" role="group" aria-label="Show one gene or readout">
                <strong className="small">Show:</strong>
                {res.targets.map((t) => {
                  const best = Math.min(...(t.comparisons ?? []).map((c) => c.p).filter(Number.isFinite))
                  const star = !Number.isFinite(best) ? '' : best < 0.001 ? ' ***' : best < 0.01 ? ' **' : best < 0.05 ? ' *' : ''
                  return <button key={t.target} type="button" className={`btn btn-sm ${focus === t.target ? 'btn-primary' : 'btn-secondary'}`} aria-pressed={focus === t.target}
                    title={t.error ?? `${t.target}: smallest p = ${Number.isFinite(best) ? fmtP(best) : 'none'}`} onClick={() => setFocus(t.target)}>{t.target}{star}</button>
                })}
                <button type="button" className={`btn btn-sm ${!focusOk ? 'btn-primary' : 'btn-secondary'}`} aria-pressed={!focusOk} onClick={() => setFocus('')}>All {res.layout === 'grouped' ? 'genes / readouts' : 'rows'} ({res.targets.length})</button>
                <span className="muted small">One at a time: its own figure, comparisons, statistics and exports (stars: its smallest p).</span>
              </div>
            )}
            {figure && applied && (() => { const ap = withChartText(applied.plot, chartText), nT = shown!.targets.filter((t) => t.values.length).length, fw = figWidths(nT, plotGroups.length, ap), w = fw.width; return (
              <div className="stack-sm bench-figure">
                <PairPicker o={plot} set={setPlot} pairs={plotPairs} />
                {smallViolin && <Note kind="info">Some groups have fewer than 5 values: a violin then shows the smoothing more than the data. A scatter dot plot or box plot is clearer for small n.</Note>}
                {ap.brk !== 'off' && !figure.broken && ap.kind !== 'stacked' && <p className="small muted">{ap.brk === 'auto' ? 'No axis break needed: the values are of similar height.' : 'Axis break: set from < to, both below the top of the axis.'}</p>}
                {figure.broken && <p className="small muted">Axis broken from {figure.broken[0]} to {figure.broken[1]}.</p>}
                {fw.narrow && <Note kind="info">The figure is {ap.figW} px wide, as you set it. Groups may overlap below {fw.needed} px. Clear Figure width to let Flame keep them apart.</Note>}
                {/* A small window scrolls the figure sideways instead of squeezing the groups into each other (automatic width only). */}
                <div className="bench-figure-scroll">
                  <div style={{ ...(w ? { width: w } : {}), maxWidth: '100%', minWidth: fw.minWidth }}>
                    <Plot data={figure.data as never} layout={(ap.testNote ? { ...figure.layout, annotations: [...((figure.layout as { annotations?: unknown[] }).annotations ?? []), { xref: 'paper', yref: 'paper', x: 1, y: 1, xanchor: 'right', yanchor: 'top', align: 'right', showarrow: false, text: wrapNote(res.sentence) }] } : figure.layout) as never} height={ap.figH} tools={false} textButton={false} exportName={`flame_bench_${ap.kind}`} />
                  </div>
                </div>
                <p className="muted small">{ap.points && ap.kind !== 'stacked' ? 'Points = replicates. ' : ''}{tested.length > 0 && ap.pvals !== 'off'
                  ? `${res.test?.startsWith('one_sample') ? `Stars: each group vs ${res.hypothetical}` : ap.kind === 'stacked' ? `P-values in each segment: vs ${res.control}` : `Brackets: ${res.allPairs ? 'all pairs of groups' : `each group vs ${res.control}`}`}${ap.pvals === 'stars' ? `; * p < 0.05, ** < 0.01, *** < 0.001${ap.hideNs ? '' : ', ns = not significant'}` : ''}${tested[0]?.posthoc ? ` (${tested[0].posthoc})` : ''}.` : ''}</p>
              </div>
            ) })()}
            <div className="table-scroll fetch-table"><table className="table compact">
              <thead><tr><th>{res.layout === 'grouped' ? 'Gene / target' : 'Target'}</th><th>Comparison</th>
                <th className="num">{res.logScale ? 'Fold change' : 'Difference'}</th>{res.logScale && <th className="num">log2 FC</th>}<th className="num">95% CI</th>
                <th className="num">p</th>{acrossCol && <th className="num">{acrossLabel}</th>}<th /></tr></thead>
              <tbody>{tested.flatMap((t) => t.comparisons!.map((c, i) => (
                <tr key={`${t.target}-${c.a}-${c.b}`}>
                  <td>{i === 0 ? <><strong>{t.target}</strong>{t.omnibus?.detail && t.comparisons!.length > 1 && <div className="muted small">{t.omnibus.name}: {t.omnibus.detail}, p = {fmtP(t.omnibus.p)}{t.omnibus.pAcross != null ? `, ${acrossLabel} = ${fmtP(t.omnibus.pAcross)}` : ''}</div>}
                    {t.omnibus?.detail && t.comparisons!.length === 1 && <div className="muted small">{t.omnibus.detail}</div>}</> : ''}</td>
                  <td className="small">{c.a} vs {c.b === 'value' ? res.hypothetical : c.b}</td>
                  <td className="num">{res.logScale ? num(c.fold) : num(c.diff)}</td>{res.logScale && <td className="num">{num(c.diff)}</td>}
                  <td className="num small">{c.lo != null && Number.isFinite(c.lo) ? (res.logScale ? `${num(2 ** c.lo)} to ${num(2 ** c.hi!)}` : `${num(c.lo)} to ${num(c.hi)}`) : '—'}</td>
                  <td className="num">{fmtP(c.pRaw ?? c.p)}</td>{acrossCol && <td className="num">{c.pRaw != null ? fmtP(c.p) : i === 0 ? fmtP(t.omnibus?.pAcross) : ''}</td>}<td><strong>{c.stars}</strong></td>
                </tr>
              )))}</tbody>
            </table></div>
            {tested.some((t) => t.comparisons!.some((c) => c.stat != null)) && (
              <details className="stack-sm">
                <summary className="small"><strong>Test details</strong> (group means, SE of the difference, {statNames} and degrees of freedom)</summary>
                <div className="table-scroll"><table className="table compact">
                  <thead><tr>{tested.length > 1 && <th>Gene / target</th>}<th>Comparison</th><th className="num">Mean 1</th><th className="num">Mean 2</th><th className="num">Mean diff.</th><th className="num">SE of diff.</th>
                    <th className="num">n1</th><th className="num">n2</th><th className="num">{statNames}</th><th className="num">DF</th><th className="num">Adjusted p (multiple comparisons)</th><th>Summary</th>
                    {acrossCol && <th className="num">{acrossLabel}</th>}</tr></thead>
                  <tbody>{tested.flatMap((t) => t.comparisons!.filter((c) => c.stat != null).map((c) => { const dp = benchDetailP(c); return (
                    <tr key={`d-${t.target}-${c.a}-${c.b}`}>{tested.length > 1 && <td>{t.target}</td>}<td className="small">{c.a} vs {c.b}</td>
                      <td className="num">{num(c.m1, 4)}</td><td className="num">{num(c.m2, 4)}</td><td className="num">{num(c.diff, 4)}</td><td className="num">{num(c.se, 4)}</td>
                      <td className="num">{c.n1}</td><td className="num">{c.n2}</td><td className="num">{num(c.stat, 3)}{statNames.includes('/') ? ` (${c.statName ?? 't'})` : ''}</td><td className="num">{num(c.df, c.df != null && Number.isInteger(c.df) ? 0 : 2)}</td>
                      <td className="num">{dp.post < 0.0001 ? '<0.0001' : dp.post.toFixed(4)}</td><td><strong>{pStars(dp.post)}</strong></td>
                      {acrossCol && <td className="num">{dp.across != null ? fmtP(dp.across) : ''}</td>}</tr>
                  ) }))}</tbody>
                </table></div>
                <p className="muted small">The comparisons are {res.allPairs ? 'between all pairs of groups' : `each group against ${res.control}`}. Summary: ns p ≥ 0.05, * &lt; 0.05, ** &lt; 0.01, *** &lt; 0.001, **** &lt; 0.0001.
                  {acrossCol ? ` The adjusted p and its summary follow from the ${statNames} and DF of each row. The stars in the figure and the table above use ${acrossLabel}.` : ''}</p>
              </details>
            )}
            {shown!.targets.filter((t) => t.error).map((t) => <Note key={t.target} kind="warning">{t.target} was not tested: {t.error}</Note>)}
            {shown!.targets.filter((t) => !t.error && t.notes?.length).map((t) => <Note key={t.target} kind="info">{shown!.targets.length > 1 ? `${t.target}: ` : ''}{t.notes!.join(' ')}</Note>)}
            {res.anova2 && (
              <div className="table-scroll"><table className="table compact">
                <thead><tr><th>Two-way ANOVA</th><th className="num">F</th><th className="num">DFn, DFd</th><th className="num">p</th><th /></tr></thead>
                <tbody>{res.anova2.map((r) => <tr key={r.effect}><td>{r.effect}</td><td className="num">{num(r.F)}</td><td className="num">{r.df1}, {r.df2}</td><td className="num">{fmtP(r.p)}</td>
                  <td><strong>{r.p < 0.001 ? '***' : r.p < 0.01 ? '**' : r.p < 0.05 ? '*' : 'ns'}</strong></td></tr>)}</tbody>
              </table></div>
            )}
            {shown!.targets.some((t) => t.assumptions) && (
              <details className="small">
                <summary>Assumptions: normality and equal SDs</summary>
                <div className="table-scroll"><table className="table compact">
                  <thead><tr><th>Gene / target</th>{res.groups.map((g) => <th key={g} className="num">Shapiro–Wilk p, {g}</th>)}<th className="num">Equal SDs p</th></tr></thead>
                  <tbody>{shown!.targets.filter((t) => t.assumptions).map((t) => (
                    <tr key={t.target}><td>{t.target}</td>
                      {res.groups.map((g) => { const nm = t.assumptions!.normality.find((x) => x.group === g); return <td key={g} className="num">{nm?.p != null ? fmtP(nm.p) : 'n < 3'}</td> })}
                      <td className="num">{t.assumptions!.equalSD ? `${fmtP(t.assumptions!.equalSD.p)} (${t.assumptions!.equalSD.name})` : '—'}</td></tr>
                  ))}</tbody>
                </table></div>
                <p className="muted">Small p-values (&lt; 0.05) suggest the data are not Gaussian (Shapiro–Wilk) or the SDs differ (then prefer Welch / Brown–Forsythe ANOVA, or a non-parametric test). With 3–4 values per group these checks have little power: a large p does not prove the assumption.</p>
              </details>
            )}
            <div className="row wrap">
              <span className="small"><strong>Methods:</strong> {res.methods}</span>
              <CopyButton label="Copy methods" text={res.methods} />

            </div>
            <details className="small" open>
              <summary><strong>Descriptive statistics</strong> ({res.logScale ? 'n, geometric mean, log2 SD and SEM, 95% CI of the geometric mean' : 'n, mean, SD, SEM, 95% CI'}, median, range)</summary>
              <TableView res={shown!} id="descriptive" />
            </details>
            <BenchExport res={shown!} name={focusOk ? focus : ''} />
            {genesLike && tested.length > 0 && <BenchGenes res={res} tested={tested} organism={organism} setOrganism={setOrganism} onCreated={onCreated} />}
          </>
        )}
      </div>
    </Modal>
  )
}

/** Save the genes (rows) of one comparison as a Flame list, with log2 fold changes as scores. */
function BenchGenes({ res, tested, organism, setOrganism, onCreated }: { res: Result; tested: Target[]; organism: number; setOrganism: (t: number) => void; onCreated: (l: AnalyteList) => void }) {
  const comps = [...new Set(tested.flatMap((t) => t.comparisons!.map((c) => `${c.a} vs ${c.b}`)))]
  const [picked, setComp] = useState(comps[0])
  const comp = benchCompOf(comps, picked)
  const [which, setWhich] = useState<'sig' | 'up' | 'down' | 'all'>('sig')
  const rows = tested.map((t) => ({ t, c: t.comparisons!.find((c) => `${c.a} vs ${c.b}` === comp) })).filter((r) => r.c)
  const keep = rows.filter(({ c }) => which === 'all' || (c!.p < 0.05 && (which === 'sig' || (which === 'up' ? c!.diff > 0 : c!.diff < 0))))
  return (
    <details className="bench-genes" open>
      <summary><strong>Save genes as a Flame list</strong></summary>
      <div className="row wrap">
        <Field label="Comparison"><select className="input input-sm" value={comp} onChange={(e) => setComp(e.target.value)}>{comps.map((c) => <option key={c}>{c}</option>)}</select></Field>
        <Field label="Genes"><select className="input input-sm" value={which} onChange={(e) => setWhich(e.target.value as typeof which)}>
          <option value="sig">Changed (p &lt; 0.05)</option><option value="up">Up (p &lt; 0.05)</option><option value="down">Down (p &lt; 0.05)</option><option value="all">All tested</option></select></Field>
        <span className="small muted">{keep.map(({ t }) => t.target).join(', ') || 'none'}</span>
      </div>
      {keep.length > 0 && keep.length < 15 && <p className="muted small">Saved as a plain list: Flame keeps fold changes as scores (a ranked list for GSEA) from 15 genes up.</p>}
      {keep.length > 0 && <SaveList ids={keep.map(({ t }) => t.target)} scores={keep.length >= 15 ? keep.map(({ c }) => Number(c!.diff.toFixed(4))) : undefined} defaultName={`Bench: ${comp}`.slice(0, 70)}
        organism={organism} setOrganism={setOrganism} idFormat="USERINPUT" meta={{ method: 'bench', comparison: comp, helper: res.helper }} onCreated={onCreated} />}
    </details>
  )
}

/**
 * Step 2: which sample columns form each group, set as in the expression boxplots: the number of groups,
 * a name and colour per group, then tick samples and send them to a group. Starts from the groups
 * guessed from the column names; columns in no group are left out of the tests.
 */
function BenchGroups({ samples, setup, setSetup, initial, maxGroups, helper, colors, palette }: {
  samples: string[]; setup: GroupSetup; setSetup: (s: GroupSetup) => void; initial: GroupSetup; maxGroups: number; helper: Helper; colors: string[]; palette: string[]
}) {
  const edit = (f: (v: GroupSetup) => GroupSetup) => setSetup(f(setup))
  const letter = (i: number) => (i < 26 ? String.fromCharCode(65 + i) : String(i + 1))
  // More groups: add "Group C", "Group D"...; fewer: the last groups go and their samples become unused.
  const setCount = (n: number) => edit((v) => {
    const names = v.names.slice(0, n)
    for (let i = names.length; i < n; i++) { let nm = `Group ${letter(i)}`, k = i; while (names.includes(nm)) nm = `Group ${letter(++k)}`; names.push(nm) }
    return { names, colors: (v.colors ?? []).slice(0, n), assign: Object.fromEntries(Object.entries(v.assign).map(([smp, g]) => [smp, g < n ? g : -1])) }
  })
  const changed = JSON.stringify({ ...setup, colors: undefined }) !== JSON.stringify({ ...initial, colors: undefined })
  const custom = (setup.colors ?? []).some(Boolean)
  return (
    <SampleGroupPicker samples={samples} names={setup.names} colors={colors}
      groupOf={(smp) => setup.assign[smp] ?? -1}
      onAssign={(ss, g) => edit((v) => ({ ...v, assign: { ...v.assign, ...Object.fromEntries(ss.map((x) => [x, g])) } }))}>
      <div className="row wrap">
        <Field label="Groups">
          <select className="input input-sm" aria-label="Number of groups" value={setup.names.length} onChange={(e) => setCount(Number(e.target.value))}>
            {Array.from({ length: maxGroups - 1 }, (_, i) => i + 2).map((n) => <option key={n} value={n}>{n} groups</option>)}
          </select>
        </Field>
        {changed && <button type="button" className="btn btn-ghost btn-sm align-end" title="Group the samples by their column names again" onClick={() => setSetup({ ...initial, colors: setup.colors })}>Reset to column names</button>}
        {custom && <button type="button" className="btn btn-ghost btn-sm align-end" title="Drop the colours picked per group and use the palette again" onClick={() => edit((v) => ({ ...v, colors: [] }))}>Reset to palette</button>}
      </div>
      <div className="row wrap">
        {setup.names.map((n, i) => (
          <Field key={i} label={`Group ${i + 1}: name and colour`}>
            <span className="row">
              <input className="input input-sm" value={n} maxLength={60} aria-label={`Name of group ${i + 1}`}
                onChange={(e) => edit((v) => ({ ...v, names: v.names.map((x, j) => (j === i ? e.target.value : x)) }))} />
              <input type="color" aria-label={`Colour of ${n}`} value={colors[i] ?? palette[i % palette.length]} style={{ width: 32, height: 28, padding: 0, border: 'none', background: 'none', cursor: 'pointer' }}
                onChange={(e) => { const c = e.target.value; edit((v) => { const cs = [...(v.colors ?? [])]; cs[i] = c; return { ...v, colors: cs } }) }} />
            </span>
          </Field>
        ))}
      </div>
      <p className="muted small">Up to {maxGroups} groups. Samples in no group are left out of the tests{helper === 'qpcr' ? ' (they are still normalised to the reference genes)' : ''}. With a paired test (paired t, ratio paired t, Wilcoxon, repeated-measures ANOVA, Friedman), the first sample of each group is paired with the first of the others, and so on, in table order.</p>
    </SampleGroupPicker>
  )
}
