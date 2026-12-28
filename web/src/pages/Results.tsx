import { cutSigns } from '../lib/volcanoCut'
import { keepPreviousData, useQuery, useQueryClient } from '@tanstack/react-query'
import { useEffect, useMemo, useRef, useState, type CSSProperties, type ReactNode } from 'react'
import { Link, useNavigate, useParams } from 'react-router-dom'
import { api, getWorkspaceId, saveText } from '../api/client'
import { useConfig, useWorkspace } from '../api/hooks'
import type { GeneScores, ReduceMethod, ResultFilters, Run, RunDetails, Term, ViewData } from '../api/types'
import type { NetworkHandle, PlotHandle } from '../components/charts'
import { CopyButton, ErrorNote, Field, LinkMenu, Modal, Note, OpenExternalButton, Segmented, Spinner } from '../components/ui'
import { geneLinks } from '../lib/links'
import { ToolLogo } from '../components/ToolLogo'
import { ThemesView } from '../features/themes/Themes'
import { GseaPlots } from '../features/results/GseaPlot'
import { Arena3DIcon, NormaIcon } from '../components/ExternalIcons'
import { UndoRedoButtons } from '../components/Undo'
import { useHistory } from '../lib/history'
import { useNetworkStyle } from '../lib/networkStyle'
import { LayoutSelect, NetworkOptions } from '../components/NetworkOptions'
import { BarchartView, ChordView, CircosView, DotplotView, HeatmapView, HiveView, LOLLIPOP_AXES, LollipopView, NetworkView, PathwayLinks, SankeyView, ScatterView, TABLE_COLUMNS, TableView, defaultBarColor, lollipopAxis, lollipopColors, type LollipopAxis, type ViewProps, type ViewSettings } from '../features/results/views'
import { svgSource } from '../components/viz'
import { openImageExport, usePlainSelection } from '../lib/imageExport'
import { saveXlsx, sheetsByCategory, termSheetRows } from '../lib/xlsx'
import { BackToWorkspace } from '../components/ui'
import { ListsPanel } from '../components/ListsPanel'
import { PaletteSelect } from '../components/PaletteSelect'
import { PaletteScope, usePaletteKey, usePaletteMode } from '../lib/palette'
import { ColorPicker } from '../components/ChartTextControls'
import { formatNum, formatP, isHttpUrl, plural, slug, splitGenes, toCsv, toHtmlTable } from '../lib/format'
import { RenameTitle } from '../components/RenameTitle'
import { defaultBackground, reportsAllSets, resultCountLabel, RunParameters, significanceText } from '../features/results/RunParameters'

const LAYOUT_LABELS: Record<string, string> = {
  force: 'Force-directed (igraph)', graphopt: 'GraphOpt', kk: 'Kamada–Kawai', mds: 'Multidimensional scaling', tree: 'Tree',
  star: 'Star', circle: 'Circle', grid: 'Grid', random: 'Random', hierarchical: 'Hierarchical (igraph tree)',
}

export const VIEW_HELP: Record<string, string> = {
  dotplot: 'Each dot is a term: position = gene ratio (or the chosen metric), size = number of your genes in the term, colour = significance.',
  barchart: 'Most significant terms, coloured by annotation source.',
  lollipop: 'The dot plot\'s terms as sticks: each stick runs from 0 to the gene ratio (or the chosen value); the head size = number of your genes in the term, colour = significance. Ranking, x axis and colours are shared with the dot plot.',
  scatter: 'Significance (x) against the share of the term covered by your genes (y).',
  'heatmap-tg': 'Which of your genes belong to which terms.',
  'heatmap-tt': 'How much terms overlap: your genes found in both terms ÷ your genes found in either (Jaccard %).',
  'heatmap-gg': 'How many of the shown terms each pair of genes shares.',
  'network-tg': 'Terms connected to the genes they contain.',
  'network-tt': 'Terms connected when they share genes (edge = similarity %).',
  'network-gg': 'Genes connected when they share terms.',
  table: 'All terms with full statistics. Click a row to select it; click a header to sort.',
  'gsea-plot': 'The classic GSEA figure for each term: the running enrichment score walks down the ranking, rising at each gene of the set and falling otherwise; its peak is the enrichment score (ES). The barcode marks where the set\'s genes sit, and the bottom panel shows the ranking scores. Genes before the peak (after it for a negative ES) are the leading edge.',
  themes: 'Overlapping terms grouped into functional themes by the genes they share; the word cloud summarises all terms (bigger = more significant). Click words or themes to select their terms.',
  sankey: 'Flows from your genes (left) through the terms they belong to (middle) to annotation sources (right). Wide flows = genes shared by many terms.',
  chord: 'Each arc is a term; ribbons join terms that share genes (ribbon width = number of shared genes). Click an arc or ribbon to select.',
  circos: 'Terms are grouped by annotation source around the circle, with your genes in their own sector. Links join terms to their genes and are bundled through each sector, so shared biology shows as thick bundles. Outer bars: −log10 p for terms, share of terms for genes. Hover a term or gene to trace its links.',
  hive: 'Genes on one axis, terms on one axis per source, ordered by rank (genes by how many terms contain them). Links connect genes to their terms.',
}

// Extra views built in the browser from existing data (server view in `from`).
const EXTRA_TABS = [
  { tabId: 'lollipop', label: 'Lollipop plot', icon: '', defaultVisible: true, hasArena3D: false, tabType: 'plotly', from: 'dotplot' },
  { tabId: 'gsea-plot', label: 'GSEA enrichment plot', icon: '', defaultVisible: false, hasArena3D: false, tabType: 'plotly', from: 'table' },
  { tabId: 'themes', label: 'Themes & word cloud', icon: '', defaultVisible: true, hasArena3D: false, tabType: 'custom', from: 'table' },
  { tabId: 'sankey', label: 'Sankey (genes → terms)', icon: '', defaultVisible: false, hasArena3D: false, tabType: 'plotly', from: 'heatmap-tg' },
  { tabId: 'chord', label: 'Chord (term overlap)', icon: '', defaultVisible: false, hasArena3D: false, tabType: 'svg', from: 'heatmap-tt' },
  { tabId: 'hive', label: 'Hive plot', icon: '', defaultVisible: false, hasArena3D: false, tabType: 'svg', from: 'heatmap-tg' },
  { tabId: 'circos', label: 'Circos (bundled)', icon: '', defaultVisible: false, hasArena3D: false, tabType: 'svg', from: 'heatmap-tg' },
]

const EMPTY_SELECTION = new Set<string>()

/** The server view a tab draws from. */
const apiViewOf = (v: string) => EXTRA_TABS.find((t) => t.tabId === v)?.from ?? v
/** Placeholder while a view loads: the last data, but only when it came from the same server view.
 *  Another view's data has no network or cells, so it would be drawn as "no edges" or an empty heatmap. */
export const keepSameView = (view: string) => <T,>(prev: T | undefined, prevQuery?: { queryKey: readonly unknown[] }) =>
  (prevQuery && apiViewOf(String(prevQuery.queryKey[3])) === apiViewOf(view) ? prev : undefined)

/** "all N" or "top X of N" terms of one plot. N counts the representative terms when redundancy is reduced. */
export function poolCaption(d: ViewData) {
  const pool = d.reduction?.after ?? d.filteredCount, rep = d.reduction ? ' representative' : ''
  return d.shownCount === pool ? `all ${pool}${rep}` : `top ${d.shownCount} of ${pool}${rep}`
}

/** The toolbar's Image export. Not offered when the figure is several panels: each panel has its own Image button. */
export const offersImage = (view: string, splitOn: boolean, upDownPanels: boolean) =>
  view !== 'table' && view !== 'themes' && view !== 'gsea-plot' && !splitOn && !upDownPanels

const BASE_COLUMNS = ['source', 'id', 'name', 'pvalue', 'intersection', 'coverage', 'genes']
/** View settings and table columns with the run's defaults: GSEA runs plot and list NES unless the user chose otherwise.
 *  The defaults are not kept in the state, so they never become an undo step. */
export function runDefaults(s: ViewSettings, cols: string[] | null, gsea: boolean) {
  return {
    settings: { ...s, xAxis: s.xAxis ?? (gsea ? 'nes' : 'geneRatio'), ...(gsea && !s.barMetric ? { barMetric: 'nes' } : {}) } as ViewSettings,
    columns: cols ?? (gsea ? [...BASE_COLUMNS.slice(0, 4), 'nes', ...BASE_COLUMNS.slice(4)] : BASE_COLUMNS),
  }
}

/** Terms of the up & down figure. With `full` (every filtered term of each list), as one figure: a term of both
 *  lists moves to the shared section, once per direction. Without it, as two panels: each list's top terms. */
export function upDownTerms(top: Record<'up' | 'down', Term[]>, full: Record<'up' | 'down', Term[]> | null) {
  if (!full) return { terms: (['up', 'down'] as const).flatMap((d) => top[d].map((t) => ({ ...t, direction: d }))), shared: [] as string[] }
  const fullIdx = { up: new Map(full.up.map((t) => [t.id, t])), down: new Map(full.down.map((t) => [t.id, t])) }
  const topIds = new Set([...top.up, ...top.down].map((t) => t.id))
  const shared = [...topIds].filter((id) => fullIdx.up.has(id) && fullIdx.down.has(id))
  const sharedSet = new Set(shared)
  const only = (d: 'up' | 'down') => top[d].filter((t) => !sharedSet.has(t.id)).map((t) => ({ ...t, direction: d, section: d }))
  return { terms: [...only('up'), ...only('down'),
    ...shared.flatMap((id) => (['up', 'down'] as const).map((d) => ({ ...fullIdx[d].get(id)!, direction: d, section: 'shared' as const })))], shared }
}

/** The terms a view draws, for the "Shown terms" exports: each source's own top N when plotted one per source,
 *  both directions on an up & down page, otherwise the view's terms. */
export async function shownTermsFor(main: Term[], split: string[] | null, perSource: (src: string) => Promise<ViewData>, upDown: Term[] | null) {
  if (split) return (await Promise.all(split.map(perSource))).flatMap((d) => d.terms)
  return upDown ?? main
}

/** One source's own plot in split mode. Shared by the plot and the "Shown terms" exports, so both use one cache entry. */
export const sourceViewQuery = (runId: string, apiView: string, view: string, filters: ResultFilters, src: string, top: number | 'all', sortBy: string,
  settings: Record<string, unknown>, viewSettings: Record<string, unknown> | null) => {
  const f = { ...filters, sources: [src] }
  return {
    queryKey: ['view', getWorkspaceId(), runId, view, f, top, sortBy, viewSettings],
    queryFn: () => api<ViewData>(`/runs/${encodeURIComponent(runId)}/view`, { body: { view: apiView, filters: f, top, sortBy, settings } }),
  }
}

/** The focused gene, if a selected term still has it. A focus left over from an earlier selection is ignored. */
export const activeFocus = (focus: string | null, terms: Term[]) =>
  focus && terms.some((t) => splitGenes(t.genes).some((g) => g.toUpperCase() === focus.toUpperCase())) ? focus : null

/** Opens an HTML table in a new tab to print or save as PDF. Saves it as a file when pop-ups are blocked.
 *  No 'noopener': with it window.open always returns null, so the file was saved on every click. */
export function printHtml(html: string, fileName: string) {
  const url = URL.createObjectURL(new Blob([html], { type: 'text/html' }))
  const w = window.open(url, '_blank')
  if (!w) saveText(html, fileName, 'text/html')
  else { w.opener = null; w.addEventListener('load', () => w.print()) }
  setTimeout(() => URL.revokeObjectURL(url), 60_000)
}

const SORTS = [
  { value: '-log10Pvalue', label: 'Significance' },
  { value: 'Term Coverage', label: 'Term coverage' },
  { value: 'Gene Ratio', label: 'Gene ratio' },
  { value: 'Fold Enrichment', label: 'Fold enrichment' },
  { value: 'NES', label: '|NES| (GSEA)' },
]
/** Rankings that make sense for this run: |NES| only for GSEA, fold enrichment only for ORA runs whose terms have it.
 *  Ranking by a metric missing on every term would just list the terms by ID. */
export function sortChoices(gsea: boolean, terms?: Term[]) {
  const fe = !gsea && (!terms || terms.some((t) => Number.isFinite(t.foldEnrichment)))
  return SORTS.filter((s) => (s.value === 'NES' ? gsea : s.value === 'Fold Enrichment' ? fe : true))
}

/** Up & down pairing: the partner run must match on everything but the list (as run_params_match on the server),
 *  so the figure never mixes two thresholds or backgrounds. */
export const pairKey = (r: Run) => {
  const p = r.params as unknown as Record<string, unknown>
  return JSON.stringify([r.toolKey, r.paradigm, r.organismTaxId, [...[r.params.datasources].flat()].sort(), p.customSourceId ?? null,
    Number(p.threshold), p.metric ?? null, p.backgroundMode ?? null, p.backgroundList ?? null])
}
/** Same pairing as pairKey, plus the namespace. A queued or running run still says "Default namespace" and a finished
 *  one stores the namespace it resolved, so "Default namespace" matches any (as on the server). */
export const pairs = (a: Run, b: Run) => {
  const x = (a.params as unknown as Record<string, unknown>).namespace ?? null, y = (b.params as unknown as Record<string, unknown>).namespace ?? null
  return pairKey(a) === pairKey(b) && (x === y || x === 'Default namespace' || y === 'Default namespace')
}

/** Terms of the selection panel. On an up & down page a selected id can be a term of the partner run (the other
 *  direction): it is taken from that run. A term of both runs is listed once per direction while the figure shows both. */
export function selectionTerms(ids: string[], own: Map<string, Term>, partner: { index: Map<string, Term>; dir: 'up' | 'down'; both: boolean } | null): Term[] {
  if (!partner) return ids.map((id) => own.get(id)).filter((t): t is Term => !!t)
  const other: 'up' | 'down' = partner.dir === 'up' ? 'down' : 'up'
  const rows = ids.flatMap((id) => {
    const a = own.get(id), b = partner.index.get(id)
    return [...(a ? [{ t: a, d: partner.dir }] : []), ...(b && (!a || partner.both) ? [{ t: b, d: other }] : [])]
  })
  // Direction labels only when the other run adds terms.
  const mixed = rows.some((r) => r.d === other)
  return rows.map((r) => (mixed ? { ...r.t, direction: r.d } : r.t))
}

// One "by" ranking for every view, most significant first by default: the table and every plot show the same top terms
// (each plot then orders its rows by its own axis, e.g. the dot plot by gene ratio).
const DEFAULT_SORT = '-log10Pvalue'

function useDebounced<T>(value: T, ms = 300) {
  const [v, setV] = useState(value)
  useEffect(() => {
    const h = setTimeout(() => setV(value), ms)
    return () => clearTimeout(h)
  }, [value, ms])
  return v
}

/** Views that draw the up- and down-regulated terms of a volcano pair together. */
const UP_DOWN_VIEWS = new Set(['dotplot', 'barchart', 'lollipop'])

/** Views that can be drawn as one standalone plot per annotation source. */
const SPLITTABLE = new Set(['dotplot', 'barchart', 'lollipop', 'scatter', 'heatmap-tg', 'heatmap-tt', 'heatmap-gg', 'sankey', 'network-tg', 'network-tt', 'network-gg', 'chord'])

function PlotView({ view, props, svgRef }: { view: string; props: ViewProps; svgRef: { current: SVGSVGElement | null } }) {
  if (view.startsWith('network')) return <NetworkView {...props} />
  switch (view) {
    case 'chord': return <ChordView {...props} svgRef={svgRef} />
    case 'dotplot': return <DotplotView {...props} />
    case 'barchart': return <BarchartView {...props} />
    case 'lollipop': return <LollipopView {...props} />
    case 'scatter': return <ScatterView {...props} />
    case 'sankey': return <SankeyView {...props} />
    default: return <HeatmapView {...props} />
  }
}

/**
 * One annotation source as a standalone plot: its own query (so its own top N), title,
 * axes, legend and image export.
 */
function SourcePlot({ src, runId, apiView, view, filters, top, sortBy, settings, viewSettings, base, networkRef }: {
  src: string; runId: string; apiView: string; view: string; filters: ResultFilters; top: number | 'all'; sortBy: string
  settings: Record<string, unknown>; viewSettings: Record<string, unknown> | null; base: Omit<ViewProps, 'data' | 'plotRef' | 'networkRef' | 'title' | 'exportName'> & { exportName: string }
  /** This panel's network handle (the toolbar's network actions reach every panel through it). */
  networkRef: { current: NetworkHandle | null }
}) {
  const plotRef = useRef<PlotHandle | null>(null)
  const svgRef = useRef<SVGSVGElement | null>(null)
  const q = useQuery({
    ...sourceViewQuery(runId, apiView, view, filters, src, top, sortBy, settings, viewSettings),
    placeholderData: keepSameView(view),
  })
  if (q.error) return <ErrorNote error={q.error} />
  if (!q.data) return <Spinner label={`Loading ${src}`} />
  if (!q.data.shownCount) return null
  return (
    <section className="chart-card source-plot">
      <p className="muted small">{src}: {poolCaption(q.data)} terms. Use “Image” on the plot to save this source as its own figure.</p>
      <PlotView view={view} svgRef={svgRef} props={{ ...base, data: q.data, plotRef, networkRef, title: src, exportName: `${base.exportName}_${slug(src)}` }} />
    </section>
  )
}

export default function ResultsPage() {
  return <PaletteScope id="results"><ResultsPageBody /></PaletteScope>
}

function ResultsPageBody() {
  const ws = getWorkspaceId()!
  const { runId = '', tab } = useParams()
  const navigate = useNavigate()
  const { data: config } = useConfig()
  const { data: summary } = useWorkspace(ws)
  const run = summary?.runs.find((r) => r.id === runId)
  // The enrichment plot exists only for GSEA runs.
  const tabs = [...(config?.resultTabs ?? []), ...EXTRA_TABS].filter((t) => t.tabId !== 'gsea-plot' || run?.paradigm === 'GSEA')
  const [visible, setVisible] = useState<string[]>(() => {
    try {
      const saved = sessionStorage.getItem('flame-visible-tabs-v5')
      if (saved) return JSON.parse(saved)
    } catch { /* ignore */ }
    return ['table', 'dotplot', 'barchart', 'lollipop', 'themes', 'network-tg']
  })
  // Results open on the table unless the URL names another view.
  const view = tab && tabs.some((t) => t.tabId === tab) ? tab : 'table'
  // The table tab always comes first.
  // GSEA runs: the enrichment plot comes right after the table, before the dot plot.
  const lead = ['table', ...(run?.paradigm === 'GSEA' ? ['gsea-plot'] : [])].filter((v) => visible.includes(v))
  const tabOrder = [...lead, ...visible.filter((v) => !lead.includes(v))]
  usePaletteKey(view)
  const palMode = usePaletteMode()
  useEffect(() => {
    if (!visible.includes(view)) setVisible((v) => [...v, view])
  }, [view, visible])
  useEffect(() => {
    try { sessionStorage.setItem('flame-visible-tabs-v5', JSON.stringify(visible)) } catch { /* ignore */ }
  }, [visible])

  const [filters, setFilters] = useState<ResultFilters>({})
  const [top, setTop] = useState<number | 'all'>(20)
  // The ranking, shared by all views (kept as a record so saved undo steps keep their shape).
  const [sortByView, setSortByView] = useState<Record<string, string>>({})
  // The user's settings and columns; the run's defaults (NES for GSEA) are added by runDefaults.
  const [userSettings, setSettings] = useState<ViewSettings>({ labels: 'name', palette: 'OrRd', layout: 'force', similarityCutoff: 10, minShared: 3 })
  const [userColumns, setColumns] = useState<string[] | null>(null)
  const { settings, columns } = useMemo(() => runDefaults(userSettings, userColumns, run?.paradigm === 'GSEA'), [userSettings, userColumns, run?.paradigm])
  // Plots: all annotation sources in one plot, or one standalone plot per source.
  const [splitSources, setSplitSources] = useState(false)
  const [selected, setSelected] = useState<Set<string>>(new Set())
  // Drawn selection; empty while an image is exported without highlighting.
  const shownSelection = usePlainSelection(selected, EMPTY_SELECTION)
  useEffect(() => {
    if (run?.paradigm === 'GSEA') setVisible((v) => (v.includes('gsea-plot') ? v : [...v, 'gsea-plot']))
  }, [run?.paradigm])
  const isGseaRun = run?.paradigm === 'GSEA'
  const sortKey = 'all'
  // All filtered terms, for the selection panel (independent of top-N).
  const all = useQuery({
    queryKey: ['view-all', ws, runId],
    queryFn: () => api<ViewData>(`/runs/${encodeURIComponent(runId)}/view`, { body: { view: 'table', top: 'all' } }),
    enabled: run?.status === 'complete',
  })
  const sorts = sortChoices(isGseaRun, all.data?.terms)
  const wantedSort = sortByView[sortKey] ?? DEFAULT_SORT
  const sortBy = sorts.some((s) => s.value === wantedSort) ? wantedSort : '-log10Pvalue'
  const setSortBy = (v: string) => setSortByView((m) => ({ ...m, [sortKey]: v }))
  const [showDetails, setShowDetails] = useState(false)
  const [moreOpen, setMoreOpen] = useState(false)
  const plotRef = useRef<PlotHandle | null>(null)
  const networkRef = useRef<NetworkHandle | null>(null)
  const panelNetRefs = useRef(new Map<string, { current: NetworkHandle | null }>())
  const svgRef = useRef<SVGSVGElement | null>(null)
  // Undo/redo covers filters, ranking, view settings, table columns and the selection.
  const history = useHistory(
    { filters, top, sortByView, settings: userSettings, columns: userColumns, splitSources, selected: [...selected].sort() },
    (snap) => {
      setFilters(snap.filters); setTop(snap.top); setSortByView(snap.sortByView); setSplitSources(snap.splitSources)
      setSettings(snap.settings); setColumns(snap.columns); setSelected(new Set(snap.selected))
    },
  )
  const netStyle = useNetworkStyle('results')
  const queryClient = useQueryClient()
  const debouncedFilters = useDebounced(filters)
  const viewSettings = { layout: settings.layout, similarityCutoff: settings.similarityCutoff, minShared: settings.minShared }

  const q = useQuery({
    queryKey: ['view', ws, runId, view, debouncedFilters, top, sortBy, view.startsWith('network') ? viewSettings : null],
    queryFn: () => api<ViewData>(`/runs/${encodeURIComponent(runId)}/view`, { body: { view: apiViewOf(view), filters: debouncedFilters, top, sortBy, settings: viewSettings } }),
    enabled: run?.status === 'complete',
    placeholderData: keepSameView(view),
  })
  // Up/down pair: this run's list was saved with a partner list (the other direction) from one volcano table or one ranked list.
  // The partner run is the latest finished run on that list with the same tool, annotation sources, threshold and background.
  const pair = useMemo(() => {
    if (!summary || !run || run.paradigm !== 'ORA') return null
    const own = summary.lists.find((l) => l.id === run.listId)
    const dir = own?.meta?.direction as 'up' | 'down' | undefined
    if (!own || !dir || !own.meta.pairId) return null
    const other = summary.lists.find((l) => l.id !== own.id && l.meta?.pairId === own.meta.pairId && l.meta?.direction && l.meta.direction !== dir)
    if (!other) return null
    const partnerRun = [...summary.runs].reverse().find((r) => r.listId === other.id && r.status === 'complete' && pairs(r, run))
    return { dir, other, partnerRun, pending: !partnerRun && summary.runs.some((r) => r.listId === other.id && (r.status === 'queued' || r.status === 'running') && pairs(r, run)) }
  }, [summary, run])
  const [dirMode, setDirMode] = useState<'off' | 'combined' | 'panels'>('combined')
  const directional = !!pair?.partnerRun && dirMode !== 'off' && UP_DOWN_VIEWS.has(view)
  const partnerId = pair?.partnerRun?.id ?? ''
  const partnerQ = useQuery({
    queryKey: ['view', ws, partnerId, view, debouncedFilters, top, sortBy, null],
    queryFn: () => api<ViewData>(`/runs/${encodeURIComponent(partnerId)}/view`, { body: { view: apiViewOf(view), filters: debouncedFilters, top, sortBy, settings: viewSettings } }),
    enabled: directional,
    placeholderData: keepPreviousData,
  })
  // Every filtered term of both runs, to find the terms enriched in both lists.
  const fullOf = (id: string) => ({
    queryKey: ['view-full', ws, id, debouncedFilters],
    queryFn: () => api<ViewData>(`/runs/${encodeURIComponent(id)}/view`, { body: { view: 'table', filters: debouncedFilters, top: 'all' } }),
    enabled: directional && dirMode === 'combined',
    placeholderData: keepPreviousData,
  })
  const ownFull = useQuery(fullOf(runId))
  const partnerFull = useQuery(fullOf(partnerId))
  const termIndex = useMemo(() => new Map((all.data?.terms ?? []).map((t) => [t.id, t])), [all.data])
  // Every term of the partner run, so terms clicked in the other direction reach the selection panel.
  const partnerAll = useQuery({
    queryKey: ['view-all', ws, partnerId],
    queryFn: () => api<ViewData>(`/runs/${encodeURIComponent(partnerId)}/view`, { body: { view: 'table', top: 'all' } }),
    enabled: !!partnerId,
  })
  const partnerIndex = useMemo(() => new Map((partnerAll.data?.terms ?? []).map((t) => [t.id, t])), [partnerAll.data])
  const sources = all.data?.availableSources ?? []
  // Terms per annotation source, for the source tabs (GO:BP, GO:CC, KEGG…).
  const sourceCounts = useMemo(() => {
    const m = new Map<string, number>()
    ;(all.data?.terms ?? []).forEach((t) => m.set(t.source, (m.get(t.source) ?? 0) + 1))
    return m
  }, [all.data])
  // The source tab that is open: 'all', one source, or none when several (but not all) are ticked in the filters.
  const sourceTab = !filters.sources || filters.sources.length === sources.length ? 'all' : filters.sources.length === 1 ? filters.sources[0] : null

  const onSelect = (ids: string[], additive: boolean) => {
    setSelected((s) => {
      if (!additive) return new Set(ids)
      const n = new Set(s)
      const allIn = ids.every((id) => n.has(id))
      ids.forEach((id) => (allIn ? n.delete(id) : n.add(id)))
      return n
    })
  }

  if (!summary || !config) return <div className="page-center"><Spinner /></div>
  if (!run) return <div className="page-center stack"><ErrorNote error="This run does not exist in your workspace." /><Link to={`/w/${ws}`}>Back to workspace</Link></div>

  const gsea = run?.paradigm === 'GSEA'
  const selectedTerms = selectionTerms([...selected], termIndex, pair?.partnerRun ? { index: partnerIndex, dir: pair.dir, both: directional } : null)
  // Pathway links of a partner term come from the partner run.
  const runOf = (t: Term) => (pair?.partnerRun && t.direction && t.direction !== pair.dir ? pair.partnerRun.id : runId)
  const sourceColor = (src: string) => config?.datasourceColors?.[src] ?? '#a1a1aa'
  const isNetwork = view.startsWith('network')
  const isSvg = view === 'chord' || view === 'hive' || view === 'circos'
  const isGsea = run.paradigm === 'GSEA'
  const arenaView = isNetwork ? view : ({ 'heatmap-tg': 'heatmap-tg', sankey: 'heatmap-tg', hive: 'heatmap-tg', circos: 'heatmap-tg', 'heatmap-tt': 'network-tt', chord: 'network-tt', 'heatmap-gg': 'network-gg' } as Record<string, string>)[view]
  const exportRows = (terms: Term[]) => terms.map((t) => ({ ...t, pvalue: formatP(t.pvalue) }))
  const exportCols = TABLE_COLUMNS.map((c) => ({ key: c.key, label: c.label }))
  const baseName = slug(`${run.title}_${run.listName}`)
  // Sources drawn as separate plots: those shown by the filters that have terms.
  const splitList = (filters.sources ?? sources).filter((s) => (sourceCounts.get(s) ?? 0) > 0)
  const canSplit = SPLITTABLE.has(view) && splitList.length > 1 && !directional
  const splitOn = splitSources && canSplit
  // Split networks: one handle per panel; the toolbar's handle forwards to all of them.
  const panelNetRef = (src: string) => {
    let r = panelNetRefs.current.get(src)
    if (!r) { r = { current: null }; panelNetRefs.current.set(src, r) }
    return r
  }
  // "Shown terms" exports: the terms drawn, with a Direction column on an up & down page.
  const upDownShown = () => {
    if (!directional || !pair || !q.data || !partnerQ.data) return null
    const mine = pair.dir === 'up'
    const top = { up: (mine ? q.data : partnerQ.data).terms, down: (mine ? partnerQ.data : q.data).terms }
    const full = dirMode === 'combined' && ownFull.data && partnerFull.data
      ? { up: (mine ? ownFull.data : partnerFull.data).terms, down: (mine ? partnerFull.data : ownFull.data).terms } : null
    return upDownTerms(top, full).terms
  }
  const shownTerms = () => shownTermsFor(q.data?.terms ?? [], splitOn ? splitList : null,
    (src) => queryClient.ensureQueryData(sourceViewQuery(runId, apiViewOf(view), view, debouncedFilters, src, top, sortBy, viewSettings, isNetwork ? viewSettings : null)),
    upDownShown())
  const saveShown = (kind: 'xlsx' | 'csv') => shownTerms().then((terms) => {
    const dirs = terms.some((t) => t.direction)
    if (kind === 'xlsx') saveXlsx(sheetsByCategory(termSheetRows(terms).map((r, i) => (dirs ? { Direction: terms[i].direction ?? '', ...r } : r)), 'Source', 'All terms'), `${baseName}_${view}.xlsx`)
    else saveText(toCsv(exportRows(terms), [...(dirs ? [{ key: 'direction', label: 'Direction' }] : []), ...exportCols]), `${baseName}_${view}.csv`, 'text/csv')
  })
  if (splitOn && isNetwork) {
    const each = () => splitList.map((src) => panelNetRefs.current.get(src)?.current).filter((h): h is NetworkHandle => !!h)
    networkRef.current = {
      fit: () => each().forEach((h) => h.fit()),
      toPng: (name) => each().forEach((h, i) => h.toPng(`${name}_${i + 1}`)),
      clusterHubs: () => each().reduce((n, h) => n + h.clusterHubs(), 0),
      clusterOutliers: () => each().reduce((n, h) => n + h.clusterOutliers(), 0),
      openClusters: () => each().forEach((h) => h.openClusters()),
      exportImage: () => undefined,
      setPhysicsRunning: (on) => each().forEach((h) => h.setPhysicsRunning(on)),
    }
  }

  return (
    <div className="results">
      <header className="results-head">
        <BackToWorkspace ws={ws} />
        <div>
          <RenameTitle kind="run" id={run.id} title={run.title} name={run.name} autoTitle={run.autoTitle} heading="h1" headingClassName="run-title"
            icon={<ToolLogo tool={run.toolKey} size={28} />} suffix={<span className="muted">· {run.listName}</span>} />
          <p className="muted small">{gsea ? 'Gene set enrichment (GSEA) · ' : ''}{run.organismName.replace(/ \[NCBI.*$/, '')} · {reportsAllSets(run) ? `${run.resultCount} gene sets reported (${run.params.metric}, no cut-off)` : `${run.resultCount} significant terms · ${run.params.metric} < ${run.params.threshold}`}</p>
        </div>
        <span className="page-actions" role="toolbar" aria-label="View actions">
          {run.status === 'complete' && !!run.resultCount && (
            <>
                {view !== 'table' && <PaletteSelect />}
                <UndoRedoButtons h={history} />
                <ExportMenu items={[
                  ...(offersImage(view, splitOn, directional && dirMode === 'panels') ? [{ label: 'Image (PNG, SVG, PDF, JPEG, WebP, TIFF)…', run: () => {
                    const name = `${baseName}_${view}`
                    if (isNetwork) networkRef.current?.exportImage(name)
                    else if (isSvg) { const src = svgSource(svgRef.current, name); if (src) openImageExport(src) }
                    else plotRef.current?.exportImage(name)
                  } }] : []),
                  { label: 'Shown terms (Excel)', run: () => saveShown('xlsx') },
                  { label: 'All filtered terms (Excel, one sheet per source)', run: () => api<ViewData>(`/runs/${runId}/view`, { body: { view: 'table', filters, top: 'all', sortBy } })
                      .then((d) => saveXlsx(sheetsByCategory(termSheetRows(d.terms), 'Source', 'All terms'), `${baseName}_all.xlsx`)) },
                  { label: 'Shown terms (CSV)', run: () => saveShown('csv') },
                  { label: 'All filtered terms (CSV)', run: () => api<ViewData>(`/runs/${runId}/view`, { body: { view: 'table', filters, top: 'all', sortBy } })
                      .then((d) => saveText(toCsv(exportRows(d.terms), exportCols), `${baseName}_all.csv`, 'text/csv')) },
                ]} />
                {arenaView && <OpenExternalButton path={`/runs/${encodeURIComponent(runId)}/arena3d`} label="Arena3D" caption="3D layers" icon={<Arena3DIcon />}
                  title="Open in Arena3D as a 3D multilayer network: terms of each annotation source on their own layer, genes on another"
                  body={{ view: arenaView, filters, top, sortBy, settings: viewSettings }} />}
                {isNetwork && <OpenExternalButton path={`/runs/${encodeURIComponent(runId)}/norma`} label="NORMA" caption="annotated groups" icon={<NormaIcon />}
                  title="Open this network in NORMA, with terms as annotated groups" body={{ view, filters, top, sortBy, settings: viewSettings }} />}
            </>
          )}
          <button className="btn btn-secondary btn-sm" onClick={() => setShowDetails(true)}>Run details</button>
        </span>
      </header>

      {run.status !== 'complete' ? (
        <div className="page-center"><Spinner label="This run is still in progress…" /></div>
      ) : !run.resultCount ? (
        <Note kind="warning">No significant terms were found. Try more annotation sources, a looser threshold, or another tool.</Note>
      ) : (
        <>
          <nav className="view-tabs" aria-label="Result views">
            {tabOrder.map((id) => {
              const t = tabs.find((x) => x.tabId === id)
              if (!t) return null
              return (
                <span key={id} className={`view-tab${id === view ? ' active' : ''}`}>
                  <button onClick={() => navigate(`/w/${ws}/runs/${runId}/${id}`)}>{t.label}</button>
                  {visible.length > 1 && (
                    <button className="tab-close" aria-label={`Hide ${t.label}`} onClick={() => {
                      const next = visible.filter((v) => v !== id)
                      setVisible(next)
                      if (id === view) navigate(`/w/${ws}/runs/${runId}/${next[0]}`)
                    }}>×</button>
                  )}
                </span>
              )
            })}
            <div className="menu-wrap">
              <button className="btn btn-ghost btn-sm" aria-expanded={moreOpen} onClick={() => setMoreOpen((o) => !o)}>+ More views</button>
              {moreOpen && (
                <div className="menu" onMouseLeave={() => setMoreOpen(false)}>
                  {tabs.filter((t) => !visible.includes(t.tabId)).map((t) => (
                    <button key={t.tabId} onClick={() => { setMoreOpen(false); setVisible((v) => [...v, t.tabId]); navigate(`/w/${ws}/runs/${runId}/${t.tabId}`) }}>{t.label}</button>
                  ))}
                  {tabs.every((t) => visible.includes(t.tabId)) && <span className="muted small menu-note">All views are open.</span>}
                </div>
              )}
            </div>
          </nav>
          {view === 'table' && sources.length > 1 && (
            <nav className="source-tabs sub-tabs" role="tablist" aria-label="Annotation source">
              <button type="button" role="tab" aria-selected={sourceTab === 'all'} className={`source-tab${sourceTab === 'all' ? ' active' : ''}`}
                onClick={() => setFilters({ ...filters, sources: undefined })}>
                All sources <span className="count">{(all.data?.terms ?? []).length.toLocaleString()}</span>
              </button>
              {sources.map((src) => (
                <button key={src} type="button" role="tab" aria-selected={sourceTab === src} className={`source-tab${sourceTab === src ? ' active' : ''}`}
                  style={{ '--src-color': sourceColor(src) } as CSSProperties} title={`Show only ${src} terms`}
                  onClick={() => setFilters({ ...filters, sources: [src] })}>
                  {src} <span className="count">{(sourceCounts.get(src) ?? 0).toLocaleString()}</span>
                </button>
              ))}
              {sourceTab === null && <span className="muted small">{filters.sources?.length} sources shown (set in Filters)</span>}
            </nav>
          )}

          <div className="results-body">
            <aside className="filters" aria-label="Your lists and filters">
              <ListsPanel />
              <h2>Filters</h2>
              <Field label="Search terms" hint={<>Words must all match; use "quotes", OR, and -exclude.</>}>
                <input className="input" type="search" value={filters.search ?? ''} placeholder='e.g. "cell cycle" -mitotic'
                  onChange={(e) => setFilters({ ...filters, search: e.target.value })} />
              </Field>
              <div className="field">
                <span className="field-label">Sources</span>
                <div className="chip-wrap">
                  {sources.map((s) => {
                    const on = !filters.sources || filters.sources.includes(s)
                    return (
                      <button key={s} type="button" className={`chip${on ? ' on' : ''}`} aria-pressed={on} style={{ borderColor: config.datasourceColors[s] }}
                        onClick={() => {
                          const cur = filters.sources ?? sources
                          const next = cur.includes(s) ? cur.filter((x) => x !== s) : [...cur, s]
                          setFilters({ ...filters, sources: next.length === sources.length ? undefined : next })
                        }}>{s}</button>
                    )
                  })}
                </div>
              </div>
              <Field label="P-value at most">
                <input className="input" type="number" step="any" min="0" value={filters.pvalueMax ?? ''} placeholder="any"
                  onChange={(e) => setFilters({ ...filters, pvalueMax: e.target.value ? Number(e.target.value) : null })} />
              </Field>
              <div className="field reduce-box">
                <label className="check"><input type="checkbox" checked={!!filters.reduce} onChange={(e) => setFilters({ ...filters, reduce: e.target.checked || undefined })} /> <strong>Reduce redundancy</strong></label>
                <span className="muted small">Keep one representative term for each group of terms that say the same thing.</span>
                {filters.reduce && (() => {
                  const method = filters.reduceMethod ?? 'genes'
                  const cutoff = filters.reduceCutoff ?? (method === 'genes' ? 0.5 : 0.7)
                  const red = q.data?.reduction
                  return (
                    <>
                      <label className="small" htmlFor="reduce-method">Similar means</label>
                      <select id="reduce-method" className="input input-sm" value={method}
                        onChange={(e) => { const m = e.target.value as ReduceMethod; setFilters({ ...filters, reduceMethod: m === 'genes' ? undefined : m, reduceCutoff: undefined }) }}>
                        <option value="genes">Shared genes (all sources)</option>
                        <option value="semantic">GO semantic similarity (Wang, as clusterProfiler)</option>
                        <option value="revigo">REVIGO (GO semantic similarity, web service)</option>
                      </select>
                      {method === 'genes' && (
                        <>
                          <label className="small" htmlFor="reduce-cutoff">Merge terms sharing at least <strong>{Math.round(cutoff * 100)}%</strong> of their genes</label>
                          <input id="reduce-cutoff" type="range" min={0.2} max={0.9} step={0.05} value={cutoff} onChange={(e) => setFilters({ ...filters, reduceCutoff: Number(e.target.value) })} />
                          <span className="muted small">Jaccard index of the genes of your list found in each term. Lower = fewer, broader groups. Works for every source; only terms of the same source are merged.</span>
                        </>
                      )}
                      {method === 'semantic' && (
                        <>
                          <label className="small" htmlFor="reduce-cutoff">Merge GO terms with similarity at least <strong>{cutoff.toFixed(2)}</strong></label>
                          <input id="reduce-cutoff" type="range" min={0.4} max={0.95} step={0.05} value={cutoff} onChange={(e) => setFilters({ ...filters, reduceCutoff: Number(e.target.value) })} />
                          <span className="muted small">Closeness in the GO graph (Wang measure, GOSemSim), the measure and default cut-off (0.7) of clusterProfiler's <em>simplify()</em>. Independent of your genes. Lower = fewer, broader groups. GO terms only: other sources are left as they are.</span>
                        </>
                      )}
                      {method === 'revigo' && (
                        <>
                          <label className="small" htmlFor="reduce-revigo-size">Resulting list</label>
                          <select id="reduce-revigo-size" className="input input-sm" value={String([0.4, 0.5, 0.7, 0.9].reduce((a, b) => (Math.abs(b - cutoff) < Math.abs(a - cutoff) ? b : a)))}
                            onChange={(e) => setFilters({ ...filters, reduceCutoff: Number(e.target.value) })}>
                            <option value="0.9">Large (similarity 0.9)</option>
                            <option value="0.7">Medium (0.7, default)</option>
                            <option value="0.5">Small (0.5)</option>
                            <option value="0.4">Tiny (0.4)</option>
                          </select>
                          <label className="small" htmlFor="reduce-revigo-measure">Semantic measure</label>
                          <select id="reduce-revigo-measure" className="input input-sm" value={filters.reduceMeasure ?? 'SIMREL'}
                            onChange={(e) => setFilters({ ...filters, reduceMeasure: e.target.value === 'SIMREL' ? undefined : (e.target.value as ResultFilters['reduceMeasure']) })}>
                            <option value="SIMREL">SimRel (default)</option>
                            <option value="LIN">Lin</option>
                            <option value="RESNIK">Resnik (normalized)</option>
                            <option value="JIANG">Jiang</option>
                          </select>
                          <span className="muted small">REVIGO (Supek et al. 2011) groups GO terms by semantic similarity, using how often each term annotates genes of your organism, and picks a representative for each group. The GO IDs and p-values (no genes) are sent to revigo.irb.hr, over plain HTTP (REVIGO has no HTTPS). GO terms only: other sources are left as they are.</span>
                          {q.isFetching && <span className="small"><Spinner /> Asking REVIGO…</span>}
                        </>
                      )}
                      {red && !q.isFetching && (
                        <span className="small"><strong>{red.before.toLocaleString()}</strong> terms → <strong>{red.after.toLocaleString()}</strong> representative terms
                          {red.untouched ? <span className="muted"> ({red.untouched.toLocaleString()} non-GO {red.untouched === 1 ? 'term' : 'terms'} left as they are)</span> : null}</span>
                      )}
                    </>
                  )
                })()}
              </div>
              <div className="field">
                <span className="field-label">Very broad terms</span>
                <label className="check small"><input type="checkbox" checked={filters.termSizeMax === 1000} onChange={(e) => setFilters({ ...filters, termSizeMax: e.target.checked ? 1000 : null })} /> Hide terms with more than 1,000 genes</label>
              </div>
              <details>
                <summary className="small">More filters</summary>
                {([['termSize', 'Term size'], ['intersection', 'Genes found'], ['termCoverage', 'Coverage %']] as const).map(([k, lab]) => (
                  <div key={k} className="range-field">
                    <span className="field-label">{lab}</span>
                    <input className="input input-sm" type="number" placeholder="min" aria-label={`${lab} minimum`} value={(filters[`${k}Min`] as number | null | undefined) ?? ''}
                      onChange={(e) => setFilters({ ...filters, [`${k}Min`]: e.target.value ? Number(e.target.value) : null })} />
                    <input className="input input-sm" type="number" placeholder="max" aria-label={`${lab} maximum`} value={(filters[`${k}Max`] as number | null | undefined) ?? ''}
                      onChange={(e) => setFilters({ ...filters, [`${k}Max`]: e.target.value ? Number(e.target.value) : null })} />
                  </div>
                ))}
              </details>
              <p className="muted small">{q.data ? `${q.data.filteredCount} of ${q.data.totalCount} terms match${q.data.reduction ? `, shown as ${q.data.reduction.after} representative terms` : ''}` : ''}</p>
              <button className="btn btn-ghost btn-sm" onClick={() => setFilters({})}>Reset filters</button>
            </aside>

            <section className="view-area">
              <div className="toolbar">
                <label>Show <select className="input input-sm" value={String(top)} onChange={(e) => setTop(e.target.value === 'all' ? 'all' : Number(e.target.value))}>
                  {[10, 20, 30, 50, 100].map((n) => <option key={n} value={n}>top {n}</option>)}<option value="all">all</option>
                </select></label>
                <label>by <select className="input input-sm" value={sortBy} onChange={(e) => setSortBy(e.target.value)}>
                  {sorts.map((s) => <option key={s.value} value={s.value}>{s.label}</option>)}
                </select></label>
                {view !== 'table' && view !== 'heatmap-gg' && (
                  <label>Labels <select className="input input-sm" value={settings.labels} onChange={(e) => setSettings({ ...settings, labels: e.target.value as 'name' | 'id' })}>
                    <option value="name">Term names</option><option value="id">Term IDs</option></select></label>
                )}
                {view === 'dotplot' && <>
                  <label>X axis <select className="input input-sm" value={settings.xAxis} onChange={(e) => setSettings({ ...settings, xAxis: e.target.value as ViewSettings['xAxis'] })}>
                    <option value="geneRatio">Gene ratio</option><option value="foldEnrichment">Fold enrichment</option><option value="coverage">Term coverage</option>
                    {isGsea && <option value="nes">NES (GSEA)</option>}</select></label>
                  <label>Colours <select className="input input-sm" value={settings.palette} onChange={(e) => setSettings({ ...settings, palette: e.target.value as ViewSettings['palette'] })}>
                    <option value="BlueRed">Blue → red</option><option>OrRd</option><option>Viridis</option><option>Cividis</option><option>Magma</option></select></label>
                </>}
                {view === 'barchart' && <>
                  <label>Bars <select className="input input-sm" value={settings.barMetric ?? 'log10p'} onChange={(e) => setSettings({ ...settings, barMetric: e.target.value as 'log10p' | 'coverage' })}>
                    <option value="log10p">Significance</option><option value="coverage">Coverage</option>{isGsea && <option value="nes">NES</option>}</select></label>
                  <label>Colours <select className="input input-sm" aria-label="Bar colours" value={settings.barColors ?? (directional && dirMode === 'combined' ? 'direction' : 'source')} onChange={(e) => setSettings({ ...settings, barColors: e.target.value as ViewSettings['barColors'] })}>
                    {directional && dirMode === 'combined' && <option value="direction">By direction (up / down)</option>}
                    <option value="source">By source</option>
                    <optgroup label="By significance">{['OrRd', 'Viridis', 'Cividis', 'Magma'].map((c) => <option key={c} value={c}>{c}</option>)}</optgroup>
                    <option value="single">One colour</option></select></label>
                  {settings.barColors === 'single' && <ColorPicker label="Bar colour" value={settings.barColor ?? ''} fallback={defaultBarColor(palMode)} defaultName="Palette colour"
                    onChange={(c) => setSettings({ ...settings, barColor: c || undefined })} />}
                </>}
                {view === 'lollipop' && (() => {
                  const terms = q.data?.terms ?? []
                  const lc = lollipopColors(settings, directional && dirMode === 'combined')
                  return <>
                    <label>Sticks <select className="input input-sm" aria-label="Stick length" value={lollipopAxis(settings, terms)}
                      onChange={(e) => { const v = e.target.value as LollipopAxis; setSettings(v === 'log10p' ? { ...settings, lollipopX: 'log10p' } : { ...settings, lollipopX: undefined, xAxis: v }) }}>
                      {(Object.keys(LOLLIPOP_AXES) as LollipopAxis[]).filter((k) => k !== 'nes' || isGsea).map((k) => <option key={k} value={k}>{LOLLIPOP_AXES[k]}</option>)}</select></label>
                    <label>Colours <select className="input input-sm" aria-label="Lollipop colours" value={lc}
                      onChange={(e) => { const v = e.target.value; setSettings(['source', 'direction', 'single'].includes(v) ? { ...settings, lollipopColors: v as ViewSettings['lollipopColors'] } : { ...settings, lollipopColors: undefined, palette: v as ViewSettings['palette'] }) }}>
                      {directional && dirMode === 'combined' && <option value="direction">By direction (up / down)</option>}
                      <optgroup label="By significance"><option value="BlueRed">Blue → red</option>{['OrRd', 'Viridis', 'Cividis', 'Magma'].map((c) => <option key={c} value={c}>{c}</option>)}</optgroup>
                      <option value="source">By source</option>
                      <option value="single">One colour</option></select></label>
                    {lc === 'single' && <ColorPicker label="Lollipop colour" value={settings.lollipopColor ?? ''} fallback={defaultBarColor(palMode)} defaultName="Palette colour"
                      onChange={(c) => setSettings({ ...settings, lollipopColor: c || undefined })} />}
                    <label>Heads <select className="input input-sm" aria-label="Head size" value={settings.lollipopSize ?? 'genes'} onChange={(e) => setSettings({ ...settings, lollipopSize: e.target.value as 'genes' | 'fixed' })}>
                      <option value="genes">Sized by genes</option><option value="fixed">All the same size</option></select></label>
                    <label>Stick colour <select className="input input-sm" aria-label="Stick colour" value={settings.lollipopStems ?? 'match'} onChange={(e) => setSettings({ ...settings, lollipopStems: e.target.value as 'match' | 'grey' })}>
                      <option value="match">As the heads</option><option value="grey">Grey</option></select></label>
                  </>
                })()}
                {(view === 'heatmap-tt' || view === 'heatmap-gg') && (
                  <label>Colours <select className="input input-sm" value={settings.heatScale ?? ''} onChange={(e) => setSettings({ ...settings, heatScale: e.target.value || undefined })}>
                    <option value="">Palette default</option>{['Viridis', 'Cividis', 'YlOrRd', 'Blues', 'Greys', 'Hot'].map((c) => <option key={c} value={c}>{c}</option>)}</select></label>
                )}
                {view === 'heatmap-tg' && (
                  <label>Rows <select className="input input-sm" value={settings.orientation ?? 'terms-rows'} onChange={(e) => setSettings({ ...settings, orientation: e.target.value as ViewSettings['orientation'] })}>
                    <option value="terms-rows">Terms</option><option value="genes-rows">Genes</option></select></label>
                )}
                {isNetwork && (
                  <label>Layout <LayoutSelect style={netStyle.style} onChange={netStyle.setStyle} staticLayout={settings.layout}
                    staticLayouts={config.networkLayouts.map((l) => ({ value: l, label: LAYOUT_LABELS[l] ?? l }))}
                    onStaticLayout={(l) => setSettings({ ...settings, layout: l })} /></label>
                )}
                {isNetwork && <NetworkOptions style={netStyle.style} onChange={netStyle.setStyle} onReset={netStyle.reset} handle={networkRef} />}
                {view === 'network-tt' && (
                  <label>Min. similarity % <input className="input input-sm input-narrow" type="number" min={1} max={100} value={settings.similarityCutoff}
                    onChange={(e) => setSettings({ ...settings, similarityCutoff: Number(e.target.value) })} /></label>
                )}
                {view === 'network-gg' && (
                  <label>Min. shared terms <input className="input input-sm input-narrow" type="number" min={1} max={50} value={settings.minShared}
                    onChange={(e) => setSettings({ ...settings, minShared: Number(e.target.value) })} /></label>
                )}
                {view === 'table' && <ColumnPicker columns={columns} setColumns={setColumns} />}
                {pair?.partnerRun && UP_DOWN_VIEWS.has(view) && (
                  <Segmented label="Up & down" value={dirMode} onChange={(v) => setDirMode(v as typeof dirMode)}
                    options={[{ value: 'combined', label: 'One figure' }, { value: 'panels', label: 'Two panels' }, { value: 'off', label: `This list only (${pair.dir})` }]} />
                )}
                {canSplit && <Segmented label="Sources" value={splitSources ? 'split' : 'together'} onChange={(v) => setSplitSources(v === 'split')}
                  options={[{ value: 'together', label: 'Together' }, { value: 'split', label: 'One plot per source' }]} />}
              </div>
              <p className="muted small view-help">{VIEW_HELP[view]}{isGsea ? ' For GSEA, positive NES = genes of the set sit at the top of your ranking; negative = at the bottom. "Genes found" are the leading-edge genes.' : ''}</p>
              <ErrorNote error={q.error} />
              {q.isLoading && <Spinner />}
              {q.data && q.data.shownCount === 0 && !directional && <Note kind="warning">No terms match the current filters.</Note>}
              {!q.isPlaceholderData && q.data?.topCap && <p className="muted small">Term-term and gene-gene views show at most the top {q.data.topCap} terms.</p>}
              {!q.isPlaceholderData && q.data?.sortBy && q.data.shownCount > 0 && q.data.sortBy !== sortBy && <p className="muted small">No term has a value for this ranking, so terms are ranked by significance.</p>}
              {splitOn && q.data && q.data.shownCount > 0 && (
                <div className="stack">
                  <p className="muted small">One standalone plot per annotation source, each with its own top {top === 'all' ? 'terms' : top} by the chosen ranking.</p>
                  {splitList.map((src) => (
                    <SourcePlot key={src} src={src} runId={runId} apiView={EXTRA_TABS.find((t) => t.tabId === view)?.from ?? view} view={view}
                      filters={debouncedFilters} top={top} sortBy={sortBy} settings={viewSettings} viewSettings={view.startsWith('network') ? viewSettings : null}
                      networkRef={panelNetRef(src)}
                      base={{ config, settings, selected: shownSelection, onSelect, networkStyle: netStyle.style, exportName: `${baseName}_${view}` }} />
                  ))}
                </div>
              )}
              {pair && !pair.partnerRun && UP_DOWN_VIEWS.has(view) && (
                <Note kind="info">This list is the <strong>{pair.dir}-regulated</strong> half of a pair. {pair.pending
                  ? <>The run on <em>{pair.other.name}</em> is still going; the up &amp; down plots appear when it finishes.</>
                  : <>Run the same tool with the same settings on <em>{pair.other.name}</em> to plot up- and down-regulated terms together.{' '}
                    <Link className="btn btn-secondary btn-sm" to={`/w/${ws}?updown=${encodeURIComponent(String(summary.lists.find((l) => l.id === run.listId)?.meta.pairId ?? ''))}`}>Open the up &amp; down GO enrichment step →</Link></>}</Note>
              )}
              {directional && q.data && (() => {
                if (partnerQ.error) return <ErrorNote error={partnerQ.error} />
                if (!partnerQ.data) return <Spinner label="Loading the other direction" />
                const byDir = { [pair!.dir]: { data: q.data, name: run.listName }, [pair!.dir === 'up' ? 'down' : 'up']: { data: partnerQ.data, name: pair!.other.name } } as Record<'up' | 'down', { data: ViewData; name: string }>
                const View = view === 'dotplot' ? DotplotView : view === 'lollipop' ? LollipopView : BarchartView
                const props = { config, settings, selected: shownSelection, onSelect, networkRef, networkStyle: netStyle.style }
                const cut = (pair!.other.meta?.cutoffs ?? {}) as { log2fc?: number; pvalue?: number; inclusive?: number }
                const cutText = cut.log2fc != null && cut.pvalue != null ? ` (|log2FC| ${cutSigns(cut.inclusive).above} ${cut.log2fc}, p ${cutSigns(cut.inclusive).p} ${cut.pvalue})` : ''
                if (dirMode === 'panels') return (
                  <div className="stack">
                    {(['up', 'down'] as const).map((d) => (
                      <section key={d} className="chart-card source-plot">
                        <p className="muted small"><span className={`dir-badge dir-${d}`}>{d === 'up' ? '▲ up' : '▼ down'}</span> {byDir[d].name}: {byDir[d].data.shownCount
                          ? poolCaption(byDir[d].data) + ' terms'
                          : 'no terms match the current filters'}{d === 'up' ? cutText : ''}</p>
                        {byDir[d].data.shownCount > 0 && <View {...props} data={byDir[d].data} plotRef={d === pair!.dir ? plotRef : { current: null }}
                          title={`${d === 'up' ? 'Up' : 'Down'}-regulated · ${byDir[d].name}`} exportName={`${baseName}_${view}_${d}`} />}
                      </section>
                    ))}
                  </div>
                )
                // One figure: the top terms of each list; a term enriched in both lists (significant in the
                // other list's results too) moves to the shared section, drawn for both directions.
                if (!ownFull.data || !partnerFull.data) return <Spinner label="Finding terms enriched in both lists" />
                const full = { [pair!.dir]: ownFull.data, [pair!.dir === 'up' ? 'down' : 'up']: partnerFull.data } as Record<'up' | 'down', ViewData>
                const { terms: mergedTerms, shared } = upDownTerms({ up: byDir.up.data.terms, down: byDir.down.data.terms }, { up: full.up.terms, down: full.down.terms })
                const merged: ViewData = { ...q.data,
                  terms: mergedTerms,
                  shownCount: byDir.up.data.shownCount + byDir.down.data.shownCount,
                  availableSources: [...new Set([...byDir.up.data.availableSources, ...byDir.down.data.availableSources])] }
                if (!merged.terms.length) return <Note kind="warning">No terms match the current filters in either direction.</Note>
                return <>
                  <p className="muted small">The top {top === 'all' ? 'terms' : top} of each list by the chosen ranking{cutText}: terms of the <strong>up-regulated</strong> genes ({byDir.up.name}) at the top, to the right;
                    {shared.length > 0 ? ` ${plural(shared.length, 'term')} enriched in both lists in the middle, on both sides;` : ''} terms of the <strong>down-regulated</strong> genes ({byDir.down.name}) at the bottom, to the left.</p>
                  <View {...props} data={merged} plotRef={plotRef} exportName={`${baseName}_${view}_up-down`} />
                </>
              })()}
              {!splitOn && !directional && q.data && q.data.shownCount > 0 && (() => {
                const props = { data: q.data, config, settings, selected: shownSelection, onSelect, plotRef, networkRef, networkStyle: netStyle.style, exportName: `${baseName}_${view}` }
                switch (view) {
                  case 'dotplot': return <DotplotView {...props} />
                  case 'barchart': return <BarchartView {...props} />
                  case 'lollipop': return <LollipopView {...props} />
                  case 'scatter': return <ScatterView {...props} />
                  case 'table': return <TableView {...props} columns={columns} runId={runId} />
                  case 'sankey': return <SankeyView {...props} />
                  case 'chord': return <ChordView {...props} svgRef={svgRef} />
                  case 'hive': return <HiveView {...props} svgRef={svgRef} />
                  case 'circos': return <CircosView {...props} svgRef={svgRef} />
                  case 'gsea-plot': return <GseaPlots runId={runId} terms={q.data.terms} chosen={selectedTerms} exportName={baseName} />
                  case 'themes': return <ThemesView path={`/runs/${encodeURIComponent(runId)}/themes`} body={{ filters: debouncedFilters }} baseName={baseName}
                    terms={all.data?.terms ?? []} onSelect={onSelect} colorOf={sourceColor} />
                  default: return view.startsWith('heatmap') ? <HeatmapView {...props} /> : <NetworkView {...props} />
                }
              })()}
              <p className="muted small">Tip: click, box- or lasso-select items to add them to the selection panel. Shift-click adds to the selection.</p>
            </section>

            <SelectionPanel terms={selectedTerms} config={config} baseName={baseName} taxid={run.organismTaxId} runOf={runOf} onRemove={(id) => onSelect([id], true)} onClear={() => setSelected(new Set())}
              allTerms={all.data?.terms ?? []} listName={run.listName} runId={runId} partnerRunId={pair?.partnerRun?.id} onSelect={onSelect}
              top={<RunParameters run={run} onMore={() => setShowDetails(true)} />} />
          </div>
        </>
      )}
      {showDetails && <RunDetailsModal runId={runId} onClose={() => setShowDetails(false)} />}
    </div>
  )
}

function ColumnPicker({ columns, setColumns }: { columns: string[]; setColumns: (c: string[]) => void }) {
  const [open, setOpen] = useState(false)
  return (
    <div className="menu-wrap">
      <button className="btn btn-ghost btn-sm" onClick={() => setOpen((o) => !o)} aria-expanded={open}>Columns</button>
      {open && (
        <div className="menu" onMouseLeave={() => setOpen(false)}>
          {TABLE_COLUMNS.map((c) => (
            <label key={c.key} className="check">
              <input type="checkbox" checked={columns.includes(c.key)} onChange={() => setColumns(columns.includes(c.key) ? columns.filter((x) => x !== c.key) : [...columns, c.key])} />
              {c.label}
            </label>
          ))}
        </div>
      )}
    </div>
  )
}

/** The site a term link opens. MSigDB links (e.g. clusterProfiler TF and miRNA sets) name MSigDB, whatever the source. */
export const termLinkProvider = (link: string | null, source: string, providers?: Record<string, string>) =>
  /^https?:\/\/(www\.)?gsea-msigdb\.org\//.test(link ?? '') ? 'MSigDB' : providers?.[source] ?? 'source database'

export function ExportMenu({ items, label = 'Export' }: { items: { label: string; run: () => void }[]; label?: string }) {
  const [open, setOpen] = useState(false)
  return (
    <div className="menu-wrap">
      <button className="btn btn-secondary btn-sm" onClick={() => setOpen((o) => !o)} aria-expanded={open}>{label} ▾</button>
      {open && (
        <div className="menu menu-right" onMouseLeave={() => setOpen(false)}>
          {items.map((i) => <button key={i.label} onClick={() => { setOpen(false); i.run() }}>{i.label}</button>)}
        </div>
      )}
    </div>
  )
}

type GeneRank = 'selected' | 'all' | 'score' | 'input'
interface RankedGene { gene: string; inSelected: number; inAll: number; score: number | null; position: number | null; terms: string[] }

/** The run's own input list, by id: a list renamed, or deleted and made again under the same name, must not lend its scores. */
export const runListQuery = (listId: string) => ({
  queryKey: ['list-for-genes', getWorkspaceId(), listId],
  queryFn: () => api<{ ids: string[]; scores?: number[] }>(`/lists/${encodeURIComponent(listId)}`),
  staleTime: 5 * 60_000, retry: false,
})

/** Score and position of each gene of a run's terms in the run's own list. The server maps term genes (often symbols)
 *  back to the list's IDs (often Ensembl or Entrez) and looks the list up by the run's list id. */
export const runGeneScoresQuery = (runId: string) => ({
  queryKey: ['gene-scores', getWorkspaceId(), runId],
  queryFn: () => api<GeneScores>(`/runs/${encodeURIComponent(runId)}/gene-scores`),
  staleTime: 5 * 60_000, retry: false,
})

/** Genes with their scores, and their positions when known (otherwise the order of `ids`). */
type ScoreData = { ids: string[]; scores?: (number | null | undefined)[]; positions?: (number | null | undefined)[] } | undefined
/** A run's gene scores as ScoreData, keyed by the term genes. */
export const fromGeneScores = (d?: GeneScores): ScoreData => d && ({
  ids: d.genes.map((g) => g.gene), scores: d.genes.map((g) => g.score), positions: d.genes.map((g) => g.position),
})
/** Positions and scores by gene (uppercase). Scores come from this run, then from the partner run of an
 *  up & down pair, so genes of the other direction keep theirs. Positions are from this run only. */
export function geneScores(own: ScoreData, partner?: ScoreData) {
  const up = (g: string) => g.toUpperCase()
  const pos = new Map<string, number>(), sc = new Map<string, number>()
  ;(own?.ids ?? []).forEach((g, i) => {
    const p = own?.positions ? own.positions[i] : i + 1
    if (typeof p === 'number' && !pos.has(up(g))) pos.set(up(g), p)
  })
  ;[own, partner].forEach((l) => (l?.ids ?? []).forEach((g, i) => { const v = l?.scores?.[i]; if (typeof v === 'number' && !sc.has(up(g))) sc.set(up(g), v) }))
  return { pos, sc }
}

/**
 * Genes of the selected terms, ranked (by how many selected terms contain
 * them, how many significant terms overall, the list's own scores, or their
 * position in the input list). Click a gene to see its terms and select them.
 */
function GeneRanking({ terms, allTerms, listName, runId, partnerRunId, taxid, focus, setFocus, onSelect, colorOf }: {
  terms: Term[]; allTerms: Term[]; listName: string; runId: string; partnerRunId?: string; taxid: number; focus: string | null; setFocus: (g: string | null) => void
  onSelect: (ids: string[], additive: boolean) => void; colorOf: (source: string) => string | undefined
}) {
  const ownQ = useQuery(runGeneScoresQuery(runId))
  const partnerQ = useQuery({ ...runGeneScoresQuery(partnerRunId ?? ''), enabled: !!partnerRunId })
  const ranked = !!ownQ.data?.ranked
  const [by, setBy] = useState<GeneRank | null>(null)
  // One term selected: every gene is in it once, so rank by how many significant terms share the gene.
  const mode: GeneRank = by ?? (ranked ? 'score' : terms.length === 1 ? 'all' : 'selected')
  const [limit, setLimit] = useState(30)
  const genes = useMemo(() => {
    const up = (g: string) => g.toUpperCase()
    const { pos, sc } = geneScores(fromGeneScores(ownQ.data), partnerRunId ? fromGeneScores(partnerQ.data) : undefined)
    const allCount = new Map<string, number>()
    allTerms.forEach((t) => splitGenes(t.genes).forEach((g) => allCount.set(up(g), (allCount.get(up(g)) ?? 0) + 1)))
    const m = new Map<string, RankedGene>()
    terms.forEach((t) => splitGenes(t.genes).forEach((g) => {
      const r = m.get(up(g)) ?? { gene: g, inSelected: 0, inAll: allCount.get(up(g)) ?? 0, score: sc.get(up(g)) ?? null, position: pos.get(up(g)) ?? null, terms: [] }
      if (!r.terms.includes(t.id)) { r.inSelected += 1; r.terms.push(t.id) }
      m.set(up(g), r)
    }))
    const key = (r: RankedGene) => mode === 'selected' ? -r.inSelected * 1e6 - r.inAll : mode === 'all' ? -r.inAll * 1e3 - r.inSelected
      : mode === 'score' ? -(Math.abs(r.score ?? 0)) : (r.position ?? 1e9)
    return [...m.values()].sort((a, b) => key(a) - key(b) || a.gene.localeCompare(b.gene))
  }, [terms, allTerms, ownQ.data, partnerRunId, partnerQ.data, mode])
  const value = (r: RankedGene) => mode === 'selected' ? r.inSelected : mode === 'all' ? r.inAll : mode === 'score' ? r.score ?? 0 : r.position ?? 0
  const max = Math.max(1e-9, ...genes.map((r) => Math.abs(value(r))))
  const fmt = (r: RankedGene) => mode === 'score' ? (r.score == null ? '—' : formatNum(r.score, 3)) : mode === 'input' ? (r.position == null ? '—' : `#${r.position}`) : String(value(r))
  const f = focus ? genes.find((r) => r.gene === focus) : null
  const withGene = focus ? allTerms.filter((t) => splitGenes(t.genes).some((g) => g.toUpperCase() === focus.toUpperCase())).map((t) => t.id) : []
  if (!genes.length) return null
  return (
    <section className="gene-rank" aria-label="Genes of the selected terms">
      <div className="row between wrap">
        <h3>Genes <span className="count">{genes.length}</span></h3>
        <CopyButton compact title="Copy the genes in this order" text={genes.map((r) => r.gene).join('\n')} />
      </div>
      <label className="small">Rank by{' '}
        <select className="input input-sm" value={mode} onChange={(e) => { setBy(e.target.value as GeneRank); setLimit(30) }}>
          <option value="selected">selected terms containing the gene</option>
          <option value="all">all significant terms containing it</option>
          {ranked && <option value="score">score in your list (|value|)</option>}
          <option value="input">position in your list</option>
        </select>
      </label>
      {ownQ.data?.listChanged && (mode === 'score' || mode === 'input') && <p className="muted small">{listName} was edited after this run. Scores and positions are from its current contents.</p>}
      <ol className="gene-rank-list">
        {genes.slice(0, limit).map((r, i) => {
          const v = value(r)
          return (
            <li key={r.gene} className={focus === r.gene ? 'on' : ''}>
              <button type="button" className="gene-rank-row" onClick={() => setFocus(focus === r.gene ? null : r.gene)} aria-pressed={focus === r.gene}
                title={`${r.gene}: in ${r.inSelected} selected and ${r.inAll} significant terms${r.score != null ? ` · score ${r.score}` : ''}${r.position ? ` · #${r.position} in your list` : ''}`}>
                <span className="muted rank-n">{i + 1}</span>
                <span className="gene-name">{r.gene}</span>
                <span className="gene-bar"><i style={{ width: `${(Math.abs(v) / max) * 100}%`, background: mode === 'score' ? (v < 0 ? '#2563eb' : '#e11d48') : undefined }} /></span>
                <span className="small gene-val">{fmt(r)}</span>
              </button>
              {taxid === 9606 && <a className="gc-mini" href={`https://www.genecards.org/cgi-bin/carddisp.pl?gene=${encodeURIComponent(r.gene)}`} target="_blank" rel="noopener noreferrer"
                title={`${r.gene} in GeneCards`} aria-label={`${r.gene} in GeneCards`}>GC</a>}
            </li>
          )
        })}
      </ol>
      {genes.length > limit && <button className="btn btn-ghost btn-sm" onClick={() => setLimit((l) => l + 50)}>Show more ({genes.length - limit} left)</button>}
      {f && (
        <div className="gene-focus small">
          <div className="row between wrap"><strong><LinkMenu label={f.gene} links={geneLinks(f.gene, taxid)} /></strong>
            <button className="icon-btn" aria-label="Close gene details" onClick={() => setFocus(null)}>×</button></div>
          <div>In {f.inSelected} of the selected terms{f.score != null ? ` · score ${formatNum(f.score, 3)}` : ''}{f.position ? ` · #${f.position} in ${listName}` : ''}</div>
          <ul className="plain-list">{f.terms.map((id) => { const t = terms.find((x) => x.id === id); return t ? <li key={id}><span className="dot" style={{ background: colorOf(t.source) }} />{t.name}</li> : null })}</ul>
          {withGene.length > f.inSelected && <button className="btn btn-secondary btn-sm" onClick={() => onSelect(withGene, true)}>Add all {withGene.length} terms with {f.gene}</button>}
        </div>
      )}
    </section>
  )
}

function SelectionPanel({ terms, config, baseName, taxid, runOf, onRemove, onClear, allTerms, listName, runId, partnerRunId, onSelect, top }: {
  terms: Term[]; config: ReturnType<typeof useConfig>['data']; baseName: string; taxid: number; runOf: (t: Term) => string; onRemove: (id: string) => void; onClear: () => void
  allTerms: Term[]; listName: string; runId: string; partnerRunId?: string; onSelect: (ids: string[], additive: boolean) => void
  /** Shown above the selection: the run's parameters. */
  top?: ReactNode
}) {
  const [open, setOpen] = useState<string | null>(null)
  const [chosenFocus, setFocus] = useState<string | null>(null)
  // A focused gene that no selected term has (e.g. after Clear) would fade every term with no way back.
  const focus = activeFocus(chosenFocus, terms)
  const hasFocus = (t: Term) => !!focus && splitGenes(t.genes).some((g) => g.toUpperCase() === focus.toUpperCase())
  // Up & down page: a term of both lists is listed once per direction.
  const dirs = terms.some((t) => t.direction)
  const keyOf = (t: Term) => `${t.direction ?? ''}:${t.id}`
  const cols = [...(dirs ? [{ key: 'direction', label: 'Direction' }] : []), { key: 'source', label: 'Source' }, { key: 'id', label: 'Term ID' }, { key: 'name', label: 'Term' }, { key: 'pvalue', label: 'P-value' }, { key: 'genes', label: 'Genes' }]
  const rows = terms.map((t) => ({ ...t, pvalue: formatP(t.pvalue) }))
  const sheetRows = termSheetRows(terms).map((r, i) => (dirs ? { Direction: terms[i].direction ?? '', ...r } : r))
  return (
    <aside className="selection" aria-label="Selected terms">
      {top}
      <div className="row between">
        <h2>Selected <span className="count">{terms.length}</span></h2>
        {terms.length > 0 && <button className="btn btn-ghost btn-sm" onClick={() => { setFocus(null); onClear() }}>Clear</button>}
      </div>
      {terms.length > 0 && (
        <div className="row wrap sel-copy">
          <CopyButton label="Copy term names" text={terms.map((t) => t.name).join('\n')} />
          <CopyButton label="Copy all genes" title="Copy every gene of the selected terms, one per line" text={[...new Set(terms.flatMap((t) => splitGenes(t.genes)))].join('\n')} />
        </div>
      )}
      {!terms.length && <p className="muted small">Click terms in any view to collect them here, see their genes and export them.</p>}
      <ul className="plain-list">
        {terms.map((t) => (
          <li key={keyOf(t)} className={`sel-item${focus ? (hasFocus(t) ? ' has-gene' : ' no-gene') : ''}`}>
            <div className="row between">
              <button className="sel-title" onClick={() => setOpen(open === keyOf(t) ? null : keyOf(t))} aria-expanded={open === keyOf(t)}>
                <span className="dot" style={{ background: config?.datasourceColors[t.source] }} />
                {t.direction && <><span className={`dir-badge dir-${t.direction}`}>{t.direction === 'up' ? '▲ up' : '▼ down'}</span> </>}{t.name}
              </button>
              <span className="row">
                <CopyButton compact text={splitGenes(t.genes).join('\n')} title={`Copy the genes of ${t.name}`} />
                <button className="icon-btn" aria-label={`Remove ${t.name}`} onClick={() => onRemove(t.id)}>×</button>
              </span>
            </div>
            {open === keyOf(t) && (
              <div className="sel-detail small">
                <div>{t.id} · {t.source} · p = {formatP(t.pvalue)}</div>
                <div>{runOf(t)?.startsWith('reactome') ? <>{t.intersection} genes · pathway of {formatNum(t.termSize)} Reactome entities</> : <>{t.intersection} of {formatNum(t.termSize)} genes</>}</div>
                <div className="gene-chips">{splitGenes(t.genes).slice(0, 40).map((g) => <span key={g} className="gene"><LinkMenu label={g} links={geneLinks(g, taxid)} /></span>)}
                  {splitGenes(t.genes).length > 40 && <span className="muted small">+{splitGenes(t.genes).length - 40} more (copy to get all)</span>}</div>
                {isHttpUrl(t.link) && <a href={t.link} target="_blank" rel="noopener noreferrer">Open in {termLinkProvider(t.link, t.source, config?.linkProviders)} ↗</a>}
                <PathwayLinks from={{ runId: runOf(t) }} termId={t.id} />
              </div>
            )}
          </li>
        ))}
      </ul>
      {terms.length > 0 && <GeneRanking terms={terms} allTerms={allTerms} listName={listName} runId={runId} partnerRunId={partnerRunId} taxid={taxid} focus={focus} setFocus={setFocus} onSelect={onSelect}
        colorOf={(src) => config?.datasourceColors[src]} />}
      {terms.length > 0 && (
        <div className="row wrap">
          <CopyButton text={terms.map((t) => `${dirs ? `${t.direction ?? ''}\t` : ''}${t.id}\t${t.name}\t${formatP(t.pvalue)}\t${t.genes}`).join('\n')} />
          <button className="btn btn-ghost btn-sm" onClick={() => saveXlsx(sheetsByCategory(sheetRows, 'Source', 'Selected terms'), `${baseName}_selection.xlsx`)}>Excel</button>
          <button className="btn btn-ghost btn-sm" onClick={() => saveText(toCsv(rows, cols), `${baseName}_selection.csv`, 'text/csv')}>CSV</button>
          <button className="btn btn-ghost btn-sm" onClick={() => saveText(toHtmlTable('Selected terms', rows, cols), `${baseName}_selection.html`, 'text/html')}>HTML</button>
          <button className="btn btn-ghost btn-sm" onClick={() => printHtml(toHtmlTable('Selected terms', rows, cols), `${baseName}_selection.html`)}>Print / PDF</button>
        </div>
      )}
    </aside>
  )
}

function RunDetailsModal({ runId, onClose }: { runId: string; onClose: () => void }) {
  const q = useQuery({ queryKey: ['details', getWorkspaceId(), runId], queryFn: () => api<RunDetails>(`/runs/${encodeURIComponent(runId)}/details`) })
  const d = q.data
  const text = d ? [
    `Tool: ${d.tool}`, `Organism: ${d.organismName}`, `Input list: ${d.listName} (${d.inputSize} IDs)`,
    `Mapped: ${d.mappedCount}`, `Background: ${d.backgroundList ?? defaultBackground(d)}`,
    `Namespace: ${d.params.namespace}`, `Correction: ${reportsAllSets(d) ? significanceText(d) : `${d.params.metric} < ${d.params.threshold}`}`,
    `Sources: ${[d.params.datasources].flat().join(', ')}`, `${resultCountLabel(d)}: ${d.significantTerms}`,
  ].join('\n') : ''
  return (
    <Modal title="Run details" onClose={onClose} palette={false} subtitle="Everything needed to report or reproduce this analysis.">
      {q.isLoading && <Spinner />}
      <ErrorNote error={q.error} />
      {d && (
        <div className="stack">
          <dl className="details">
            <dt>Tool</dt><dd>{d.tool}</dd>
            <dt>Organism</dt><dd>{d.organismName}</dd>
            <dt>Input list</dt><dd>{d.listName} ({plural(d.inputSize ?? 0, 'ID')})</dd>
            <dt>Background</dt><dd>{d.backgroundList ?? defaultBackground(d)}{d.backgroundSize ? ` · ${d.backgroundSize.toLocaleString()} genes` : ''}</dd>
            <dt>ID namespace</dt><dd>{d.params.namespace}</dd>
            <dt>Significance</dt><dd>{reportsAllSets(d) ? significanceText(d) : `${d.params.metric} < ${d.params.threshold}`}</dd>
            <dt>Sources searched</dt><dd>{[d.params.datasources].flat().join(', ')}</dd>
            <dt>Sources with hits</dt><dd>{(d.sourcesWithHits ?? []).join(', ') || 'none'}</dd>
            <dt>{resultCountLabel(d)}</dt><dd>{d.significantTerms}</dd>
            <dt>Mapped input IDs</dt><dd>{d.mappedCount} of {d.inputSize}</dd>
          </dl>
          {!!d.unmapped?.length && <details><summary>{plural(d.unmapped.length, 'ID')} could not be mapped</summary><p className="mono small">{d.unmapped.join(', ')}</p></details>}
          {!!d.noHitAnalytes?.length && <details><summary>{plural(d.noHitAnalytes.length, 'input')} in no significant term</summary><p className="mono small">{d.noHitAnalytes.join(', ')}</p></details>}
          {!!d.messages?.length && <Note kind="warning">{d.messages.join(' ')}</Note>}
          <div className="row end"><CopyButton text={text} label="Copy summary" /></div>
        </div>
      )}
    </Modal>
  )
}
