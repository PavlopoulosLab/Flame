import { useQuery, useQueryClient } from '@tanstack/react-query'
import { QrCodeButton } from '../components/QrCode'
import { useCallback, useEffect, useMemo, useRef, useState } from 'react'
import { createPortal } from 'react-dom'
import { Link, useNavigate, useSearchParams } from 'react-router-dom'
import { api, downloadFromApi, getWorkspaceId } from '../api/client'
import { useConfig, useDeleteList, useInvalidateWorkspace, useRenameList, useUpdateListContents, useWorkspace } from '../api/hooks'
import type { AnalyteList, Run } from '../api/types'
import { BusyBar, CopyButton, EmptyState, ErrorNote, Modal, Note, Spinner } from '../components/ui'
import { useUndoToast } from '../components/Undo'
import { MethodGrid, type InputKind } from '../features/inputs/MethodPicker'
import { InputModal } from '../features/inputs/InputModal'
import { NewRunPanel } from '../features/NewRunPanel'
import { UpDownRunPanel } from '../features/UpDownRunPanel'
import { forgetListContents, QuickActionModal, type QuickAction } from '../features/utilities/QuickActions'
import { formatNum, plural } from '../lib/format'
import { JobsWindow, ProgressBar, type JobProgress } from '../components/Progress'
import { ToolLogo } from '../components/ToolLogo'
import { RenameTitle } from '../components/RenameTitle'
import { ConceptIcon, IconLabel } from '../components/Icons'
import { AnalysesPanel, taskSection } from '../features/analyses/Analyses'
import { AnalysisHistory } from '../features/history/History'
import { startTask } from '../features/analyses/tasks'
import { saveXlsx } from '../lib/xlsx'
import { SessionModal, SessionStatusPill, useSaveShortcut, useSessionStatus, type Tab as SessionTab } from '../features/session/Session'
import { activeJobsDelay } from '../lib/poll'

type Dialog =
  | { type: 'input'; kind: InputKind; example?: boolean; text?: string; fileName?: string; view?: string; listIds?: string[] }
  | { type: 'quick'; action: QuickAction; listId?: string }
  | { type: 'newRun'; listId?: string; listIds?: string[]; preset?: 'celltypes' | 'literature' }
  | { type: 'session'; tab?: SessionTab }
  | { type: 'updown'; pairId: string }
  | null

/** The URL once ?updown= has opened its dialog: drop it (else every tab click reopens the dialog) and show Enrichment. */
export function updownOpened(p: URLSearchParams) {
  const n = new URLSearchParams(p); n.delete('updown'); n.set('tab', 'enrich'); return n
}

/** Removes a run from the workspace it was in, even if another one is open when the undo toast runs out. */
export const deleteRunIn = (ws: string, id: string) => api(`/runs/${encodeURIComponent(id)}`, { method: 'DELETE', keepalive: true, workspace: ws })

/** Tooltip of the Compare button for `n` selected finished runs. */
/** A finished run can be compared, also one that found no terms: it searched and missed, which counts in the agreement. */
export const canCompare = (r: { status: string }) => r.status === 'complete'

export const compareHint = (n: number, withTerms = n) => n < 2 ? 'Select two or more finished runs to compare them'
  : withTerms < 2 ? 'At least two of the selected runs need significant terms'
  : n > 10 ? 'At most ten runs can be compared at a time. Untick some, or clear the selection and use Select all with the Tool and List filters.' : ''

/** "+ Add list" is off when the workspace has the most lists allowed (0 means no limit). */
export const atListLimit = (n: number, max: number) => max > 0 && n >= max

export default function WorkspacePage() {
  const ws = getWorkspaceId()!
  const { data, error, isLoading } = useWorkspace(ws)
  const { data: config } = useConfig()
  const [dialog, setDialog] = useState<Dialog>(null)
  // The list saved last from an input dialog: confirmed on the Input tab, where the user lands again.
  const [savedList, setSavedList] = useState<AnalyteList | null>(null)
  const sessionStatus = useSessionStatus(ws, data)
  // Ctrl/⌘+S: a failed save is said on the page (no dialog is open).
  const [saveErr, setSaveErr] = useState<string | null>(null)
  useSaveShortcut(ws, useCallback(() => { setSaveErr(null); sessionStatus.refetch() }, [sessionStatus]), setSaveErr)
  const [params, setParams] = useSearchParams()
  const [selected, setSelected] = useState<string[]>([])
  const [toolFilter, setToolFilter] = useState<string>('all')
  const [listFilter, setListFilter] = useState<string>('all')
  const navigate = useNavigate()
  const invalidate = useInvalidateWorkspace()
  const exampleStarted = useRef(false)
  const [hiddenRuns, setHiddenRuns] = useState<Set<string>>(new Set())
  // Another workspace opened in this page (e.g. a session loaded into a new one): run ids repeat across workspaces,
  // so the hidden and ticked runs of the old one must not carry over.
  const [pageWs, setPageWs] = useState(ws)
  if (pageWs !== ws) { setPageWs(ws); setHiddenRuns(new Set()); setSelected([]); setSaveErr(null) }
  const undoToast = useUndoToast()
  const removeRun = (r: Run) => {
    setHiddenRuns((h) => new Set(h).add(r.id))
    setSelected((s) => s.filter((x) => x !== r.id))
    undoToast(`Removed ${r.title}.`,
      () => setHiddenRuns((h) => { const n = new Set(h); n.delete(r.id); return n }),
      () => deleteRunIn(ws, r.id).then(invalidate))
  }
  const [exampleNote, setExampleNote] = useState<string | null>(null)
  const [openTask, setOpenTask] = useState<string | null>(null)

  // Preloaded examples, one per analysis option. Started from the Home tab
  // (?example=<kind>) or the Examples menu in the rail.
  const runExample = useCallback(async (kind: string) => {
    setExampleNote(null)
    const SOURCES = ['GO:BP', 'GO:MF', 'GO:CC', 'KEGG', 'REAC']
    const exampleList = async (name = 'Example genes', kind: 'upload' | 'dex_genes' = 'upload') => {
      const ex = await api<{ text: string }>(`/inputs/examples/${kind}`)
      return api<AnalyteList>('/lists', { body: { name, text: ex.text, organismTaxId: 9606, uniqueName: true, meta: { source: 'example' } } })
    }
    // 200 of the 500 genes most changed by dexamethasone, for the examples about that experiment.
    const dexList = () => exampleList('Example 200 dexamethasone genes', 'dex_genes')
    const rankedList = async () => {
      const ex = await api<{ text: string }>('/inputs/examples/ranked')
      return api<AnalyteList>('/lists', { body: { name: 'Example ranked genes (DE)', text: ex.text, ranked: true, skipFirstRow: true, organismTaxId: 9606, uniqueName: true, meta: { source: 'example', method: 'volcano-ranked' } } })
    }
    const deLists = async () => {
      const d = await api<{ up: string[]; down: string[] }>('/inputs/examples/de_lists')
      const up = await api<AnalyteList>('/lists', { body: { name: 'Example up-regulated', ids: d.up, organismTaxId: 9606, uniqueName: true, meta: { source: 'example', method: 'volcano' } } })
      const down = await api<AnalyteList>('/lists', { body: { name: 'Example down-regulated', ids: d.down, organismTaxId: 9606, uniqueName: true, meta: { source: 'example', method: 'volcano' } } })
      return { up, down, both: [...d.up, ...d.down] }
    }
    const toSection = (type: string) => setParams((p) => { const n = new URLSearchParams(p); n.set('tab', taskSection(type)); n.delete('example'); return n }, { replace: true })
    const runTask = async (body: Record<string, unknown>, note: string) => {
      const t = await startTask(body)
      toSection(String(body.type)); setOpenTask(t.id); setExampleNote(note)
    }
    const startRuns = (body: Record<string, unknown>) => api<{ created: string[] }>('/runs', { body: { threshold: 0.05, ...body } })
    const preselect = (ids: string[]) => setSelected(ids)
    switch (kind) {
      case 'demo': {
        const list = await exampleList()
        await startRuns({ listId: list.id, tools: ['gprofiler', 'string'], datasources: SOURCES })
        setExampleNote('Example loaded: 200 human genes are being analysed with g:Profiler and STRING. Open a run when it finishes, or select both and press Compare.')
        break
      }
      case 'upset': {
        // Up- and down-regulated genes and 200 drawn at random from the 500 most significant (dexamethasone, airway):
        // the UpSet plot shows how that list splits into up and down.
        await deLists()
        await dexList()
        invalidate()
        setDialog({ type: 'input', kind: 'upset' })
        return
      }
      case 'gsea': {
        const list = await rankedList()
        await startRuns({ listId: list.id, paradigm: 'GSEA', tools: ['clusterprofiler'], datasources: ['HALLMARK', 'KEGG', 'REAC', 'GO:BP'] })
        setExampleNote('GSEA example: all 12,426 expressed genes of a differential-expression experiment (airway, dexamethasone), ranked by sign(log2FC) × −log10 p, are tested against MSigDB Hallmark, KEGG, Reactome and GO with clusterProfiler/fgsea. Positive NES = up-regulated sets, negative = down-regulated.')
        break
      }
      case 'compare-tools': {
        const list = await exampleList()
        const r = await startRuns({ listId: list.id, tools: ['gprofiler', 'string', 'enrichr', 'panther', 'clusterprofiler', 'reactome'], datasources: ['GO:BP', 'KEGG', 'REAC'] })
        preselect(r.created)
        setExampleNote(`Compare tools: the same 200 genes run through ${r.created.length} tools on GO:BP, KEGG and Reactome. The runs are preselected — press Compare when they finish, then open Statistics to see how far the tools agree.`)
        break
      }
      case 'compare-strategies': {
        const ranked = await rankedList()
        const { up, down, both } = await deLists()
        const sig = await api<AnalyteList>('/lists', { body: { name: 'Example significant (up + down)', ids: both, organismTaxId: 9606, uniqueName: true, meta: { source: 'example', method: 'volcano' } } })
        const g = await startRuns({ listId: ranked.id, paradigm: 'GSEA', tools: ['clusterprofiler'], datasources: ['HALLMARK', 'KEGG', 'REAC'] })
        const o = await startRuns({ listId: sig.id, tools: ['clusterprofiler'], datasources: ['HALLMARK', 'KEGG', 'REAC'] })
        preselect([...g.created, ...o.created])
        void up; void down
        setExampleNote('Compare strategies: the same experiment analysed two ways with clusterProfiler on Hallmark, KEGG and Reactome — GSEA on all genes ranked by their change, and over-representation (ORA) on the significant genes only (|log2FC| ≥ 1, p ≤ 0.05). Press Compare when both finish.')
        break
      }
      case 'compare-lists': {
        const { up, down } = await deLists()
        const a = await startRuns({ listId: up.id, tools: ['gprofiler'], datasources: SOURCES })
        const b = await startRuns({ listId: down.id, tools: ['gprofiler'], datasources: SOURCES })
        preselect([...a.created, ...b.created])
        setExampleNote('Compare lists: up- and down-regulated genes of the example experiment, each analysed with g:Profiler. Press Compare when both finish to see which functions go up, which go down and which are shared.')
        break
      }
      case 'reactome': {
        const list = await dexList()
        const r = await startRuns({ listId: list.id, tools: ['reactome', 'gprofiler'], datasources: ['REAC'] })
        preselect(r.created)
        setExampleNote('Reactome example: the 200 dexamethasone genes are analysed by Reactome\'s own Analysis Service and, for comparison, by g:Profiler on its copy of Reactome. Open the Reactome run and click a pathway: “Pathway links” opens the diagram with your genes highlighted. Press Compare to see where the two analyses agree.')
        break
      }
      case 'gmt': {
        const gmt = await api<{ text: string; name: string }>('/inputs/examples/gmt')
        const src = await api<{ id: string }>('/sources', { body: { name: gmt.name, text: gmt.text } })
        const list = await exampleList()
        await startRuns({ listId: list.id, tools: [], sourceIds: [src.id], datasources: [] })
        setExampleNote('Custom gene sets: the MSigDB Hallmark collection was uploaded as a GMT file and tested on 200 example genes (hypergeometric test, Benjamini–Hochberg). Upload your own GMT file in the New run panel (Your own pathway sets) the same way.')
        break
      }
      case 'modules': // the modules analysis now lives in the protein network (Find modules)
      case 'ppi': {
        const list = await exampleList()
        invalidate()
        setDialog({ type: 'quick', action: 'ppi', listId: list.id })
        break
      }
      case 'tf':
      case 'kinase': {
        const { up } = await deLists()
        await runTask({ type: kind, listId: up.id }, kind === 'tf'
          ? 'Transcription factors example: ChEA3 ranks the factors that may drive the 200 genes raised by dexamethasone in airway cells (Himes et al. 2014). Glucocorticoid-response factors such as FOXO1, KLF15 and NR4A1 should rank high.'
          : 'Kinases example: KEA3 ranks kinases whose substrates and partners are over-represented among the genes raised by dexamethasone (Himes et al. 2014); SGK1-related and metabolic kinases are expected.')
        break
      }
      case 'tf-fly': {
        // Fly genes induced by infection: RcisTarget on the fly genes themselves (no ortholog mapping).
        const ex = await api<{ text: string }>('/inputs/examples/fly_immune')
        const list = await api<AnalyteList>('/lists', { body: { name: 'Example fly infection-induced genes', text: ex.text, organismTaxId: 7227, uniqueName: true, meta: { source: 'example' } } })
        invalidate()
        await runTask({ type: 'tf', listId: list.id, method: 'rcistarget' },
          'Fly transcription factors example: RcisTarget looks for DNA motifs near 49 Drosophila genes induced by infection through the Toll and Imd pathways (antimicrobial peptides, Bomanins, PGRPs, Turandots), using the fly genes themselves. The NF-κB factors Relish (Rel), Dif and Dorsal (dl), which bind the κB sites of these genes, should rank at the top.')
        break
      }
      case 'drugs': {
        const { up, down } = await deLists()
        await runTask({ type: 'drugs', upListId: up.id, downListId: down.id, kind: 'chemical' },
          'Drug signatures example: the up- and down-regulated genes of the dexamethasone experiment are compared with LINCS L1000 compound signatures. Glucocorticoids (dexamethasone, hydrocortisone) should appear under “mimic”, and the glucocorticoid-receptor antagonist mifepristone under “reverse” — a built-in sanity check.')
        break
      }
      case 'celltypes': {
        const ex = await api<{ text: string }>('/inputs/examples/reduction')
        const rows = ex.text.split('\n').map((l) => l.split('\t'))
        const ci = rows[0].indexOf('cell_type')
        const nk = rows.slice(1).filter((r) => r[ci] === 'NK cells').map((r) => r[0])
        const list = await api<AnalyteList>('/lists', { body: { name: 'Example NK-cell genes (PBMC 3k)', ids: nk, organismTaxId: 9606, uniqueName: true, meta: { source: 'example', method: 'reduction' } } })
        const cfg = await api<{ datasourceCategories: { category: string; sources: { id: string }[] }[] }>('/config', { workspace: null })
        const ct = cfg.datasourceCategories.find((c) => c.category === 'Cell types')?.sources.map((x) => x.id) ?? []
        await startRuns({ listId: list.id, tools: ['enrichr', 'clusterprofiler'], datasources: ct })
        setExampleNote(`Cell types example: the ${nk.length} genes of the NK-cell island of the PBMC 3k UMAP (10x Genomics; Zheng et al. 2017) are tested against PanglaoDB, CellMarker, Azimuth, Tabula Sapiens and MSigDB C8 marker sets. NK cells should come out on top.`)
        break
      }
      case 'literature': {
        const list = await dexList()
        const cfg = await api<{ datasourceCategories: { category: string; sources: { id: string }[] }[] }>('/config', { workspace: null })
        const lit = cfg.datasourceCategories.find((c) => c.category === 'Literature')?.sources.map((x) => x.id) ?? []
        await startRuns({ listId: list.id, tools: ['string', 'enrichr'], datasources: lit })
        setExampleNote('Literature example: the 200 dexamethasone genes are tested against PubMed (STRING), GeneSigDB published signatures and Rummagene gene sets from PubMed Central papers. Glucocorticoid and asthma studies should rank high; each term links to its article.')
        break
      }
      case 'robustness': {
        const list = await dexList()
        await runTask({ type: 'robustness', listId: list.id, sources: ['GO:BP', 'REAC', 'HALLMARK'] },
          'Robustness example: are the terms enriched in the 200 dexamethasone genes stable? 50 subsamples of 80% of the genes and 50 random lists of the same size are tested against GO:BP, Reactome and Hallmark.')
        break
      }
      case 'activity':
        setDialog({ type: 'input', kind: 'expression', example: true, view: 'activity' })
        return
      case 'survival':
        setDialog({ type: 'input', kind: 'expression', view: 'survival' })
        return
      case 'variants':
      case 'gwas':
        navigate(`/w/${ws}/variants?example=${kind}`)
        return
      default:
        if (['upload', 'snps', 'textmining', 'volcano', 'reduction', 'expression', 'mirna', 'disease', 'pubmed', 'geo', 'clinvar', 'tcga', 'nutrition', 'bench', 'interactors', 'pathway'].includes(kind)) setDialog({ type: 'input', kind: kind as InputKind, example: true })
        else if (kind === 'dbsnp') setDialog({ type: 'input', kind: 'clinvar', example: true }) // old example links
        return
    }
    invalidate()
  }, [invalidate, navigate, ws, setParams])

  // ?updown=<pairId>: open the up/down GO step (linked from a run's results).
  useEffect(() => {
    const pairId = params.get('updown')
    if (!pairId || !data) return
    // One update: a second setParams in the same tick would start again from the old URL and keep ?updown.
    setParams(updownOpened, { replace: true })
    setDialog({ type: 'updown', pairId })
  }, [params, data, setParams]) // eslint-disable-line react-hooks/exhaustive-deps

  useEffect(() => {
    const kind = params.get('example')
    if (!kind || !data || exampleStarted.current) return
    exampleStarted.current = true
    setParams({}, { replace: true })
    runExample(kind).catch((e) => setExampleNote(`The example could not be loaded: ${e.message}`))
  }, [params, data, setParams, runExample])

  const runs = (data?.runs ?? []).filter((r) => !hiddenRuns.has(r.id))
  const lists = data?.lists ?? []
  const shownRuns = runs.filter((r) => (toolFilter === 'all' || r.toolKey === toolFilter) && (listFilter === 'all' || r.listName === listFilter))
  // Runs that can be ticked for comparison: finished, with results (and matching the filters above).
  const selectable = shownRuns.filter((r) => canCompare(r))
  const selectableRuns = selected.filter((id) => runs.find((r) => r.id === id && canCompare(r)))
  // At least two of them need terms: a run that found nothing only counts against the terms of the others.
  const withTerms = selectableRuns.filter((id) => (runs.find((r) => r.id === id)?.resultCount ?? 0) > 0).length
  const pending = runs.filter((r) => r.status === 'queued' || r.status === 'running').length

  const step = lists.length === 0 ? 1 : runs.length === 0 ? 2 : 3

  // "+ Add list" always shows the ways to add a list: switch to Input, scroll to the top and
  // flash the options (on the Input tab, or scrolled down, switching tab alone changed nothing visible).
  const [addPulse, setAddPulse] = useState(0)
  useEffect(() => {
    if (!addPulse) return
    const reduce = window.matchMedia?.('(prefers-reduced-motion: reduce)').matches
    window.scrollTo({ top: 0, behavior: reduce ? 'auto' : 'smooth' })
  }, [addPulse])
  if (isLoading) return <div className="page-center"><Spinner label="Opening workspace" /></div>
  if (error) {
    return (
      <div className="page-center stack">
        <ErrorNote error={error} />
        <Link className="btn btn-primary" to="/start?new=1">
          Start a new workspace
        </Link>
      </div>
    )
  }

  // A workspace with no lists yet opens on the Input tab; otherwise on Enrichment.
  const section = (params.get('tab') === 'variants' ? 'input' : (params.get('tab') as WorkspaceSection)) || (data && lists.length === 0 ? 'input' : 'enrich') // old ?tab=variants links open Input
  const setSection = (t: WorkspaceSection) => setParams((p) => { const n = new URLSearchParams(p); n.set('tab', t); return n }, { replace: true })
  const addList = () => { setSection('input'); setAddPulse((n) => n + 1) }
  const maxLists = config?.limits.maxLists ?? 30
  const listsFull = atListLimit(lists.length, maxLists)
  const loadExample = (k: string) => runExample(k).catch((e) => setExampleNote(`The example could not be loaded: ${e.message}`))

  return (
    <div className="workspace-page">
      <div className="ws-topbar">
        <ShareBanner ws={ws} expires={data?.expires} />
        <SessionStatusPill status={sessionStatus.data} onOpen={(tab) => setDialog({ type: 'session', tab })} />
        <ExamplesMenu onPick={loadExample} />
      </div>
      {exampleNote && <Note kind="success">{exampleNote}</Note>}
      {saveErr && (
        <div className="note note-error saved-note" role="alert">
          <span>The session was not saved. {saveErr}</span>
          <span className="row">
            <button className="btn btn-secondary btn-sm" onClick={() => { setSaveErr(null); setDialog({ type: 'session', tab: 'save' }) }}>Open Save</button>
            <button className="icon-btn" aria-label="Dismiss" onClick={() => setSaveErr(null)}>×</button>
          </span>
        </div>
      )}

      <div className="workspace">
        <aside className="rail sec-data" aria-label="Your data">
          <div className="sec-label"><ConceptIcon name="upload" size={18} /> Your data</div>
          <ListsSection lists={lists} max={config?.limits.maxLists ?? 30} onAdd={addList} onCompare={(ids) => setDialog({ type: 'input', kind: 'upset', listIds: ids })} onRunMany={(ids) => { setSection('enrich'); setDialog({ type: 'newRun', listIds: ids }) }}
            onRun={(id) => setDialog({ type: 'newRun', listId: id })} onQuick={(action, id) => setDialog({ type: 'quick', action, listId: id })} />
          <AnalysisHistory ws={ws} runs={runs} onOpen={(h) => {
            // A finished run opens its results; a run still going shows the Enrichment tab; analyses open in their own tab.
            if (h.kind === 'run') { if (h.status === 'complete') navigate(`/w/${ws}/runs/${encodeURIComponent(h.id)}`); else setSection('enrich') }
            else if (h.kind === 'analysis') { setSection(taskSection(h.taskType ?? '')); setOpenTask(h.id) }
            else navigate(`/w/${ws}/variants/${encodeURIComponent(h.id)}`)
          }} />
        </aside>

        <div className="workspace-main">
          <nav className="sec-tabs" role="tablist" aria-label="Analyses">
            {SECTIONS.map((t) => (
              <button key={t.id} role="tab" aria-selected={section === t.id} className={`sec-tab sec-${t.id}${section === t.id ? ' active' : ''}`} onClick={() => setSection(t.id)}>
                <ConceptIcon name={t.icon} size={22} />
                <span><strong>{t.label}</strong><span className="small">{t.hint}</span></span>
                {t.id === 'enrich' && runs.length > 0 && <span className="sec-count">{runs.length}{pending ? ` · ${pending} running` : ''}</span>}
              </button>
            ))}
          </nav>

          {section === 'input' && (
            <section className="sec-panel sec-input" aria-label="Input">
              <div className="page-header"><div><h1>Add a list</h1><p className="muted">How would you like to provide your genes? Every option has a <em>Load example</em> button.</p></div></div>
              {savedList && lists.some((l) => l.id === savedList.id) && (
                <div className="note note-success saved-note" role="status">
                  <span>Saved <strong>{savedList.name}</strong> ({plural(savedList.size, 'ID')}). It is in your lists on the left — add another list below, or analyse this one.</span>
                  <span className="row">
                    <button className="btn btn-primary btn-sm" onClick={() => { setSection('enrich'); setDialog({ type: 'newRun', listId: savedList.id }) }}>Run enrichment</button>
                    <button className="icon-btn" aria-label="Dismiss" onClick={() => setSavedList(null)}>×</button>
                  </span>
                </div>
              )}
              {listsFull && <p className="note note-warning">This workspace already has the maximum of {maxLists} lists. Delete one to add another.</p>}
              <div key={addPulse} className={addPulse ? 'flash-once' : undefined}>
                <MethodGrid lists={lists} disabledAll={listsFull} onPick={(kind) => (kind === 'variants' ? navigate(`/w/${ws}/variants`) : setDialog({ type: 'input', kind }))} />
              </div>
              <AnalysesPanel area="input" lists={lists} onAddList={addList} open={openTask} setOpen={setOpenTask}
                onExample={loadExample} onPpi={() => setDialog({ type: 'quick', action: 'ppi' })} />
              <VariantsPanel ws={ws} />
            </section>
          )}

          {section === 'enrich' && (
            <section className="sec-panel sec-enrich" aria-label="Functional enrichment">
              {runs.length === 0 && <ol className="progress-steps" aria-label="Progress">
                <li className={step >= 1 ? (step > 1 ? 'done' : 'current') : ''}><span>1</span> Add a list</li>
                <li className={step >= 2 ? (step > 2 ? 'done' : 'current') : ''}><span>2</span> Run enrichment</li>
                <li className={step >= 3 ? 'current' : ''}><span>3</span> Explore and compare</li>
              </ol>}
              <div className="page-header">
                <div>
                  <h1>Enrichment runs</h1>
                  <p className="muted">
                    {runs.length ? `${plural(runs.length, 'run')}${pending ? ` · ${pending} in progress` : ''}` : 'Results of each tool appear here as cards.'}
                  </p>
                </div>
                <div className="row">
                  <button className="btn btn-secondary" disabled={withTerms < 2 || selectableRuns.length > 10}
                    title={compareHint(selectableRuns.length, withTerms)}
                    onClick={() => navigate(`/w/${ws}/compare?runs=${selectableRuns.join(',')}`)}>
                    <IconLabel icon="compare">Compare{selectableRuns.length ? ` (${selectableRuns.length})` : ''}</IconLabel>
                  </button>
                  <button className="btn btn-primary" disabled={!lists.length} onClick={() => setDialog({ type: 'newRun' })}>
                    <IconLabel icon="run">New run</IconLabel>
                  </button>
                </div>
              </div>
              {lists.length === 0 ? (
                <EmptyState title="Start by adding a gene list">
                  <p>Paste IDs, upload a file, or pick genes from a plot. Not sure? Load an example and see how it works.</p>
                  <div className="row center">
                    <button className="btn btn-primary" onClick={addList}>Add a list</button>
                    <button className="btn btn-secondary" onClick={() => setDialog({ type: 'input', kind: 'upload', example: true })}>Use example genes</button>
                  </div>
                </EmptyState>
              ) : runs.length === 0 ? (
                <EmptyState title="Your list is ready — now run an enrichment">
                  <p>Choose one or more tools. The defaults (GO and KEGG, FDR &lt; 0.05) are a good start.</p>
                  <button className="btn btn-primary" onClick={() => setDialog({ type: 'newRun' })}>Run enrichment</button>
                </EmptyState>
              ) : (
                <>
                  <div className="filters-row" role="group" aria-label="Filter runs">
                    <label>Tool{' '}
                      <select className="input input-sm" value={toolFilter} onChange={(e) => setToolFilter(e.target.value)}>
                        <option value="all">All tools</option>
                        {[...new Set(runs.map((r) => r.toolKey))].map((k) => <option key={k} value={k}>{runs.find((r) => r.toolKey === k)?.tool}</option>)}
                      </select>
                    </label>
                    <label>List{' '}
                      <select className="input input-sm" value={listFilter} onChange={(e) => setListFilter(e.target.value)}>
                        <option value="all">All lists</option>
                        {[...new Set(runs.map((r) => r.listName))].map((n) => <option key={n} value={n}>{n}</option>)}
                      </select>
                    </label>
                    <button className="btn btn-ghost btn-sm" disabled={selectable.length === 0 || selectable.every((r) => selected.includes(r.id))}
                      title={toolFilter === 'all' && listFilter === 'all' ? 'Select every finished run that has results' : 'Select every finished run with results that matches the Tool and List filters'}
                      onClick={() => setSelected((cur) => [...new Set([...cur, ...selectable.map((r) => r.id)])])}>Select all{selectable.length ? ` (${selectable.length})` : ''}</button>
                    {selected.length > 0 && <button className="btn btn-ghost btn-sm" onClick={() => setSelected([])}>Clear selection</button>}
                    <span className="muted small">{selected.length > 0 ? `${plural(selected.length, 'run')} selected. ` : ''}{selected.length > 10 ? 'At most ten runs can be compared at a time — untick some. ' : ''}Tick two or more runs to compare them{selectable.length < shownRuns.length ? '; runs that are still in progress or failed cannot be selected' : ''}.</span>
                  </div>
                  <div className="run-grid">
                    {shownRuns.map((r) => (
                      <RunCard key={r.id} run={r} onRemove={() => removeRun(r)} selected={selected.includes(r.id)}
                        onToggle={() => setSelected((s) => (s.includes(r.id) ? s.filter((x) => x !== r.id) : [...s, r.id]))}
                        onOpen={() => navigate(`/w/${ws}/runs/${r.id}`)} />
                    ))}
                  </div>
                </>
              )}
            </section>
          )}


          {section === 'regulators' && (
            <AnalysesPanel lists={lists} onAddList={addList} open={openTask} setOpen={setOpenTask}
              onExample={(k) => runExample(k).catch((e) => setExampleNote(`The example could not be loaded: ${e.message}`))}
              onPpi={() => setDialog({ type: 'quick', action: 'ppi' })} />
          )}

          {section === 'tools' && (
            <section className="sec-panel sec-tools" aria-label="Gene and protein tools">
              <div className="page-header"><div><h1>Gene and protein tools</h1><p className="muted">Work on one of your lists; results can be saved as new lists.</p></div></div>
              <div className="tool-grid-ws">
                {TOOLS.map((t) => (
                  <button key={t.action} type="button" className="tool-tile" disabled={!lists.length} onClick={() => setDialog({ type: 'quick', action: t.action })}>
                    <ConceptIcon name={t.icon} size={36} />
                    <strong>{t.title}</strong>
                    <span className="muted small">{t.text}</span>
                  </button>
                ))}
              </div>
              {!lists.length && <p className="muted small">Add a list first, or <button className="link-btn" onClick={() => loadExample('ppi')}>load an example list</button>.</p>}
            </section>
          )}
        </div>
      </div>

      {dialog?.type === 'input' && (
        <InputModal key={`${dialog.kind}-${dialog.fileName ?? ''}`} kind={dialog.kind} example={dialog.example} lists={lists} onClose={() => setDialog(null)}
          initialText={dialog.text} initialFileName={dialog.fileName} initialView={dialog.view} initialListIds={dialog.listIds}
          onOpenVolcano={(text, fileName) => setDialog({ type: 'input', kind: 'volcano', text, fileName })}
          onCreated={(list, opts) => {
            if (opts?.updown && list.meta?.pairId) { setSection('enrich'); setDialog({ type: 'updown', pairId: String(list.meta.pairId) }); return }
            if (opts?.enrich) { setSection('enrich'); setDialog({ type: 'newRun', listId: list.id }); return }
            setDialog(null); setSection('input'); setSavedList(list)
          }} />
      )}
      {dialog?.type === 'quick' && (
        <QuickActionModal action={dialog.action} lists={lists} initialListId={dialog.listId} onClose={() => setDialog(null)} />
      )}
      {dialog?.type === 'newRun' && (
        <NewRunPanel lists={lists} sources={data?.sources ?? []} initialListId={dialog.listId} initialListIds={dialog.listIds} preset={dialog.preset} onClose={() => setDialog(null)}
          onUpDown={(pairId) => setDialog({ type: 'updown', pairId })} />
      )}
      {dialog?.type === 'updown' && <UpDownRunPanel ws={ws} lists={lists} pairId={dialog.pairId} onClose={() => setDialog(null)} />}
      <JobsWindow runs={runs} ws={ws} />
      {dialog?.type === 'session' && <SessionModal ws={ws} summary={data} status={sessionStatus.data} initialTab={dialog.tab} onClose={() => { setDialog(null); sessionStatus.refetch() }} />}
    </div>
  )
}

function ShareBanner({ ws, expires }: { ws: string; expires?: number }) {
  const url = `${window.location.origin}${import.meta.env.BASE_URL}w/${ws}`
  const days = expires ? Math.max(1, Math.round((expires * 1000 - Date.now()) / 86_400_000)) : null
  return (
    <div className="share-banner">
      <span>
        <strong>Bookmark this link</strong> to come back to your lists and results{days ? ` (kept for ${days} more days)` : ''}. Anyone with the link can view this workspace.
      </span>
      <code className="share-url">{url}</code>
      <CopyButton text={url} label="Copy link" />
      <QrCodeButton url={url} />
    </div>
  )
}

export function ListsSection({ lists, max, onAdd, onCompare, onRunMany, onRun, onQuick }: {
  lists: AnalyteList[]; max: number; onAdd: () => void; onCompare: (ids: string[]) => void; onRunMany: (ids: string[]) => void; onRun: (id: string) => void; onQuick: (a: QuickAction, id: string) => void
}) {
  const rename = useRenameList()
  const del = useDeleteList()
  const undoToast = useUndoToast()
  const invalidate = useInvalidateWorkspace()
  const deleteWithUndo = async (l: AnalyteList) => {
    const full = await api<AnalyteList & { scores?: number[] }>(`/lists/${l.id}`)
    await del.mutateAsync(l.id)
    undoToast(`Deleted list "${l.name}".`, () =>
      api('/lists', { body: { name: full.name, ids: full.ids, scores: full.scores, organismTaxId: full.organismTaxId,
        analyteType: full.analyteType, idFormat: full.idFormat, meta: full.meta, uniqueName: true } }).then(invalidate))
  }
  const [editing, setEditing] = useState<string | null>(null)
  const [name, setName] = useState('')
  const [menu, setMenu] = useState<string | null>(null)
  // The actions menu is drawn on <body> at a fixed position: inside the scrolling lists panel it was cut off.
  const [menuPos, setMenuPos] = useState<{ left: number; top: number | 'auto'; bottom: number | 'auto'; maxHeight: number } | null>(null)
  const openMenu = (id: string, btn: HTMLElement) => {
    if (menu === id) { setMenu(null); return }
    const r = btn.getBoundingClientRect()
    const below = window.innerHeight - r.bottom - 12, above = r.top - 12
    const up = below < 460 && above > below   // the full menu is about 440 px tall
    setMenuPos({ left: Math.max(8, Math.min(r.right - 200, window.innerWidth - 208)), ...(up ? { top: 'auto' as const, bottom: window.innerHeight - r.top + 2 } : { top: r.bottom + 2, bottom: 'auto' as const }), maxHeight: Math.max(160, up ? above : below) })
    setMenu(id)
  }
  useEffect(() => {
    if (!menu) return
    const close = () => setMenu(null)
    const onKey = (e: KeyboardEvent) => { if (e.key === 'Escape') close() }
    const onDown = (e: PointerEvent) => { if (!(e.target as HTMLElement).closest('.list-menu, .list-menu-btn')) close() }
    // Scrolling the page closes the menu; scrolling inside the menu itself must not.
    const onScroll = (e: Event) => { if (!(e.target instanceof Element && e.target.closest('.list-menu'))) close() }
    window.addEventListener('resize', close); window.addEventListener('scroll', onScroll, true)
    document.addEventListener('keydown', onKey); document.addEventListener('pointerdown', onDown)
    return () => { window.removeEventListener('resize', close); window.removeEventListener('scroll', onScroll, true); document.removeEventListener('keydown', onKey); document.removeEventListener('pointerdown', onDown) }
  }, [menu])
  const [viewing, setViewing] = useState<{ id: string; edit: boolean } | null>(null)
  // Lists ticked for comparison (ids of lists that no longer exist are ignored).
  const [ticked, setTicked] = useState<string[]>([])
  const tickedNow = ticked.filter((id) => lists.some((l) => l.id === id))
  const viewed = viewing ? lists.find((l) => l.id === viewing.id) : undefined
  const full = atListLimit(lists.length, max)   // FLAME_MAX_LISTS=0 means no limit
  return (
    <section className="rail-section">
      {/* Rendered on <body>: inside the sticky rail it would sit under the rest of the page. */}
      {viewing && viewed && createPortal(<ListContentsModal key={`${viewed.id}-${viewing.edit}`} list={viewed} startEditing={viewing.edit} onRun={() => { setViewing(null); onRun(viewed.id) }} onClose={() => setViewing(null)} />, document.body)}
      <div className="rail-head">
        <h2>Lists <span className="count">{max > 0 ? `${lists.length}/${max}` : lists.length}</span></h2>
      </div>
      <button className="btn btn-primary btn-block" onClick={onAdd} disabled={full}>+ Add list</button>
      {full && <p className="muted small">List limit reached. Delete a list to add another.</p>}
      <ErrorNote error={rename.error ?? del.error} />
      <ul className="plain-list">
        {lists.map((l) => (
          <li key={l.id} className="rail-item list-item">
            {editing === l.id ? (
              <form className="row" onSubmit={(e) => {
                e.preventDefault()
                const old = l.name
                rename.mutate({ id: l.id, name }, { onSuccess: (nl) => {
                  setEditing(null)
                  undoToast(`Renamed to "${nl.name}".`, () => rename.mutateAsync({ id: l.id, name: old }))
                } })
              }}>
                <input className="input input-sm" autoFocus value={name} onChange={(e) => setName(e.target.value)}
                  onKeyDown={(e) => e.key === 'Escape' && setEditing(null)} aria-label="New list name" maxLength={80} />
                <button className="btn btn-sm btn-primary">Save</button>
              </form>
            ) : (
              <>
                <input type="checkbox" className="list-tick" checked={tickedNow.includes(l.id)} aria-label={`Select ${l.name} for comparison`} title="Select for comparison"
                  onChange={() => setTicked(tickedNow.includes(l.id) ? tickedNow.filter((x) => x !== l.id) : [...tickedNow, l.id])} />
                <div className="list-text">
                  <button type="button" className="list-name list-open" title={`${l.name} — click to see its contents`} onClick={() => setViewing({ id: l.id, edit: false })}>{l.name}</button>
                  <span className="muted small">{formatNum(l.size)} IDs · {l.organismName.replace(/ \[NCBI.*$/, '')}{l.ranked && <> · <span className="tag-ranked" title="IDs with scores: can be used for GSEA">ranked</span></>}</span>
                </div>
                <div className="menu-wrap">
                  <button className="icon-btn list-menu-btn" aria-label={`Actions for ${l.name}`} aria-haspopup="menu" aria-expanded={menu === l.id} onClick={(e) => openMenu(l.id, e.currentTarget)}>⋯</button>
                  {menu === l.id && (
                    createPortal(<div className="menu list-menu" role="menu" style={menuPos ?? undefined}>
                      <button onClick={() => { setMenu(null); setViewing({ id: l.id, edit: false }) }}>View contents</button>
                      <button onClick={() => { setMenu(null); setViewing({ id: l.id, edit: true }) }}>Edit contents</button>
                      <button onClick={() => { setMenu(null); onRun(l.id) }}>Run enrichment</button>
                      <button onClick={() => { setMenu(null); setEditing(l.id); setName(l.name) }}>Rename</button>
                      <button onClick={() => { setMenu(null); api<{ ids: string[]; scores?: number[] }>(`/lists/${l.id}`).then((d) => saveXlsx([{ name: l.name,
                        rows: d.ids.map((id, i) => ({ ID: id, ...(d.scores ? { Score: d.scores[i] } : {}) })) }], `${l.name}.xlsx`)) }}>Download Excel</button>
                      <button onClick={() => { setMenu(null); downloadFromApi(`/lists/${l.id}/csv`, `${l.name}.csv`) }}>Download CSV</button>
                      <button onClick={() => { setMenu(null); onQuick('annotate', l.id) }}>Annotate</button>
                      <button onClick={() => { setMenu(null); onQuick('clean', l.id) }}>Check and clean</button>
                      <button onClick={() => { setMenu(null); onQuick('filter', l.id) }}>Filter</button>
                      <button onClick={() => { setMenu(null); onQuick('convert', l.id) }}>Convert IDs</button>
                      <button onClick={() => { setMenu(null); onQuick('orthologs', l.id) }}>Find orthologs</button>
                      <button onClick={() => { setMenu(null); onQuick('ppi', l.id) }}>Protein network</button>
                      <button className="danger" onClick={() => { setMenu(null); deleteWithUndo(l) }}>Delete</button>
                    </div>, document.body)
                  )}
                </div>
              </>
            )}
          </li>
        ))}
      </ul>
      {lists.length >= 2 && (
        <>
          <span className="row">
            <button type="button" className="btn btn-ghost btn-sm" disabled={tickedNow.length === lists.length} onClick={() => setTicked(lists.map((l) => l.id))}>Select all</button>
            <button type="button" className="btn btn-ghost btn-sm" disabled={!tickedNow.length} onClick={() => setTicked([])}>None</button>
          </span>
          <button className="btn btn-secondary btn-block" disabled={tickedNow.length < 1} onClick={() => onRunMany(tickedNow)}
            title="Run the same enrichment analysis on every ticked list">
            Run enrichment on selected{tickedNow.length ? ` (${tickedNow.length})` : ''}
          </button>
          <button className="btn btn-secondary btn-block" disabled={tickedNow.length < 2} onClick={() => onCompare(tickedNow.slice(0, 6))}
            title="Compare the ticked lists with an UpSet plot: intersections, unions, XOR — and save any part as a new list">
            Compare selected{tickedNow.length ? ` (${tickedNow.length})` : ''}
          </button>
          <p className="muted small">{tickedNow.length === 0 ? 'Tick lists to analyse them together, or two or more to compare them.' : tickedNow.length > 6 ? 'At most six lists can be compared; the first six are used.' : tickedNow.length === 1 ? 'Tick one more list to compare.' : 'Compare opens an UpSet plot of the ticked lists.'}</p>
        </>
      )}
    </section>
  )
}

/** A list's contents: view (with search and copy) or edit them. */
function ListContentsModal({ list, startEditing, onRun, onClose }: { list: AnalyteList; startEditing: boolean; onRun: () => void; onClose: () => void }) {
  const q = useQuery({ queryKey: ['list-contents', getWorkspaceId(), list.id], queryFn: () => api<AnalyteList & { ids: string[]; scores?: number[] }>(`/lists/${list.id}`), gcTime: 0 })
  const update = useUpdateListContents()
  const undoToast = useUndoToast()
  const [editing, setEditing] = useState(startEditing)
  // Annotations (gene symbol, Ensembl ID, description) from g:Convert, when the organism and ID type support it.
  const ann = useQuery({
    queryKey: ['list-annotations', getWorkspaceId(), list.id, list.size],
    queryFn: () => api<{ rows: { original: string; converted?: string; symbol?: string; description?: string }[] }>('/utilities/convert', { body: { listId: list.id, targetFormat: 'ENSG', mappingMode: 'best' } }),
    enabled: !editing, retry: false, staleTime: 5 * 60_000,
  })
  const annById = useMemo(() => new Map((ann.data?.rows ?? []).filter((r) => r.converted || r.symbol || r.description).map((r) => [r.original.toLowerCase(), r])), [ann.data])
  const hasAnn = annById.size > 0
  const [filter, setFilter] = useState('')
  const [text, setText] = useState<string | null>(null)
  const ids = q.data?.ids ?? []
  const scores = q.data?.scores
  const asText = (d: { ids: string[]; scores?: number[] }) => d.ids.map((id, i) => (d.scores ? `${id}\t${d.scores[i]}` : id)).join('\n')
  const original = q.data ? asText(q.data) : ''
  const draft = text ?? original
  const draftCount = draft.split(/\r?\n/).filter((x) => x.trim()).length
  const shown = useMemo(() => {
    const f = filter.trim().toLowerCase()
    return ids.map((id, i) => ({ id, score: scores?.[i], ann: annById.get(id.toLowerCase()) }))
      .filter((r) => !f || r.id.toLowerCase().includes(f) || `${r.ann?.symbol ?? ''} ${r.ann?.converted ?? ''} ${r.ann?.description ?? ''}`.toLowerCase().includes(f))
  }, [ids, scores, filter, annById])
  const MAX_ROWS = 500
  const qc = useQueryClient()
  const save = () => update.mutate({ id: list.id, text: draft }, { onSuccess: (nl) => {
    forgetListContents(qc, list.id); q.refetch(); setEditing(false); setText(null)
    undoToast(`Updated "${nl.name}": ${formatNum(nl.size)} IDs.`, () => update.mutateAsync({ id: list.id, text: original }).then(() => { forgetListContents(qc, list.id); q.refetch() }))
  } })
  return (
    <Modal title={list.name} size="xl" onClose={onClose} palette={false}
      subtitle={<>{formatNum(list.size)} IDs · {list.organismName.replace(/ \[NCBI.*$/, '')} · {list.idFormat === 'USERINPUT' ? 'IDs as provided' : list.idFormat}{list.ranked ? ' · ranked (with scores)' : ''}</>}
      footer={editing ? (
        <>
          <span className="muted small">{plural(draftCount, 'line')} · duplicates and invalid IDs are dropped on save</span>
          <button className="btn btn-ghost" onClick={() => { setEditing(false); setText(null); update.reset() }}>Cancel</button>
          <button className="btn btn-primary" disabled={update.isPending || !draft.trim() || draft === original} onClick={save}>{update.isPending ? 'Saving…' : 'Save changes'}</button>
        </>
      ) : (
        <>
          <button className="btn btn-ghost" onClick={onClose}>Close</button>
          <button className="btn btn-secondary" disabled={!q.data} onClick={() => setEditing(true)}>Edit contents</button>
          <button className="btn btn-primary" onClick={onRun}>Run enrichment</button>
        </>
      )}>
      {q.isLoading && <BusyBar label="Loading the list" expect={4} />}
      <ErrorNote error={q.error ?? update.error} />
      {update.isPending && <BusyBar label="Saving the list" expect={6} />}
      {q.data && !editing && (
        <>
          <div className="row between wrap">
            <input className="input list-filter" type="search" value={filter} placeholder={hasAnn ? 'Find an ID, name or description' : 'Find an ID in this list'} aria-label="Find in this list" onChange={(e) => setFilter(e.target.value)} />
            <span className="row">
              <span className="muted small">{filter.trim() ? `${formatNum(shown.length)} of ${formatNum(ids.length)}` : `${formatNum(ids.length)} IDs`}</span>
              <CopyButton text={shown.map((r) => r.id).join('\n')} label="Copy IDs" />
            </span>
          </div>
          {ann.isFetching && <BusyBar label="Fetching gene annotations from g:Profiler" expect={8} />}
          {!ann.isFetching && ann.data && hasAnn && <p className="muted small">Annotations from g:Profiler (g:Convert): {formatNum(ids.filter((id) => annById.has(id.toLowerCase())).length)} of {formatNum(ids.length)} IDs recognised.</p>}
          {!ann.isFetching && !hasAnn && <p className="muted small">No annotations are available for this list{ann.error instanceof Error ? ` (${ann.error.message})` : ''}.</p>}
          <div className="list-contents">
            <table className="table">
              <thead><tr><th className="num">#</th><th>ID</th>{scores && <th className="num">Score</th>}{hasAnn && <><th>Symbol</th><th>Ensembl ID</th><th>Description</th></>}</tr></thead>
              <tbody>
                {shown.slice(0, MAX_ROWS).map((r, i) => (
                  <tr key={r.id}><td className="num muted">{i + 1}</td><td className="mono">{r.id}</td>{scores && <td className="num">{r.score}</td>}
                    {hasAnn && (r.ann
                      ? <><td>{r.ann.symbol}</td><td className="mono">{r.ann.converted}</td><td className="ann-desc">{r.ann.description?.replace(/ \[Source:.*\]$/, '')}</td></>
                      : <td colSpan={3} className="muted">No annotation found</td>)}
                  </tr>
                ))}
              </tbody>
            </table>
            {shown.length === 0 && <p className="muted small">No ID matches.</p>}
            {shown.length > MAX_ROWS && <p className="muted small">Showing the first {MAX_ROWS} of {formatNum(shown.length)}. Use the search box, or Copy IDs for all of them.</p>}
          </div>
        </>
      )}
      {q.data && editing && (
        <>
          <p className="muted small">{list.ranked ? 'One "ID score" pair per line (tab, comma or space between them).' : 'One ID per line, or separated by commas, tabs or semicolons.'} Runs already made from this list keep their results; start a new run to analyse the edited list.</p>
          <textarea className="input mono list-edit" rows={16} value={draft} aria-label="List contents" spellCheck={false} onChange={(e) => setText(e.target.value)} />
        </>
      )}
    </Modal>
  )
}

function RunCard({ run, selected, onToggle, onOpen, onRemove }: { run: Run; selected: boolean; onToggle: () => void; onOpen: () => void; onRemove: () => void }) {
  const busy = run.status === 'queued' || run.status === 'running'
  const empty = run.status === 'complete' && !run.resultCount
  const canSelect = canCompare(run)
  const sources = Array.isArray(run.params?.datasources) ? run.params.datasources : [run.params?.datasources].filter(Boolean)
  return (
    <article className={`run-card${selected ? ' selected' : ''}${run.status === 'error' ? ' error' : ''}`} style={{ borderLeftColor: `var(--color-${run.toolKey}, var(--accent-color))` }}>
      <header className="run-card-head">
        <label className="run-check" title={canSelect ? 'Select to compare' : 'Only finished runs can be compared'}>
          <input type="checkbox" checked={selected} disabled={!canSelect} onChange={onToggle} aria-label={`Select ${run.title} for comparison`} />
        </label>
        <RenameTitle kind="run" id={run.id} title={run.title} name={run.name} autoTitle={run.autoTitle} heading="h3" headingClassName="run-title" icon={<ToolLogo tool={run.toolKey} size={20} />} />
        <button className="icon-btn" aria-label={`Remove ${run.title}`} title="Remove (you can undo)" onClick={onRemove}>×</button>
      </header>
      <p className="muted small">{run.listName} · {run.organismName.replace(/ \[NCBI.*$/, '')}</p>
      <p className="small">{sources.slice(0, 4).join(', ')}{sources.length > 4 ? ` +${sources.length - 4}` : ''} · {run.params?.metric} &lt; {run.params?.threshold}</p>
      <div className="run-card-foot">
        {busy && <ProgressBar progress={run.progress} status={run.status} />}
        {run.status === 'error' && <span className="text-danger small">{run.error ?? 'The tool did not respond.'}</span>}
        {empty && <span className="muted small">No significant terms{run.messages?.length ? ` — ${run.messages[0]}` : ''}</span>}
        {canSelect && !!run.resultCount && (
          <button className="btn btn-primary btn-sm" onClick={onOpen}>
            View {run.resultCount} terms →
          </button>
        )}
      </div>
    </article>
  )
}



export const WORKSPACE_EXAMPLES: { kind: string; title: string; text: string }[] = [
  { kind: 'demo', title: 'Gene list → two tools', text: '200 genes through g:Profiler and STRING' },
  { kind: 'gsea', title: 'Ranked list (GSEA)', text: 'All genes of an experiment, ranked by change' },
  { kind: 'compare-tools', title: 'Compare tools', text: 'One list, six enrichment tools' },
  { kind: 'reactome', title: 'Reactome pathways', text: 'Reactome Analysis Service vs g:Profiler' },
  { kind: 'compare-strategies', title: 'Compare strategies', text: 'GSEA on all genes vs ORA on significant genes' },
  { kind: 'compare-lists', title: 'Compare lists', text: 'Up- vs down-regulated genes' },
  { kind: 'gmt', title: 'Custom gene sets', text: 'MSigDB Hallmark uploaded as GMT' },
  { kind: 'ppi', title: 'Protein network and modules', text: 'STRING interactions of an example list; find its modules' },
  { kind: 'tf', title: 'Transcription factors', text: 'ChEA3 on genes raised by dexamethasone' },
  { kind: 'tf-fly', title: 'Transcription factors (fly)', text: 'RcisTarget on Drosophila genes induced by infection' },
  { kind: 'kinase', title: 'Kinases', text: 'KEA3 on the same genes' },
  { kind: 'drugs', title: 'Drug signatures', text: 'LINCS: which compounds mimic or reverse dexamethasone' },
  { kind: 'celltypes', title: 'Cell types', text: 'Marker genes of NK cells (PBMC 3k)' },
  { kind: 'literature', title: 'Literature', text: 'Papers reporting gene sets like yours' },
  { kind: 'robustness', title: 'Robustness check', text: 'Subsampling and random-list controls' },
  { kind: 'activity', title: 'Pathway activity', text: 'ssGSEA / PROGENy scores per sample' },
  { kind: 'volcano', title: 'Volcano plot', text: 'Select up- and down-regulated genes' },
  { kind: 'reduction', title: 'UMAP / 2D plot', text: 'Lasso a cluster on a UMAP of single cells' },
  { kind: 'expression', title: 'Expression matrix', text: 'Clusters, gene map, two-group comparison' },
  { kind: 'mirna', title: 'microRNAs', text: 'From miRNAs to their target genes' },
  { kind: 'disease', title: 'Disease genes', text: 'Asthma: Open Targets, DisGeNET, OMIM, GWAS' },
  { kind: 'interactors', title: 'Interactors', text: 'Partners of TP53 and MDM2 in STRING' },
  { kind: 'pathway', title: 'Pathway genes', text: 'Genes of a Reactome apoptosis pathway' },
  { kind: 'pubmed', title: 'PubMed genes', text: 'Genes of articles on glucocorticoids in airway muscle' },
  { kind: 'geo', title: 'GEO signature', text: 'GSE52778: dexamethasone vs untreated airway cells' },
  { kind: 'clinvar', title: 'ClinVar variants', text: 'Pathogenic cystic fibrosis variants and their genes' },
  { kind: 'bench', title: 'Bench Data (qPCR)', text: 'Ct values → ΔΔCt, test and figure' },
  { kind: 'nutrition', title: 'Nutrient genes', text: 'Curcumin: CTD interactions, ChEMBL targets, UniProt' },
  { kind: 'tcga', title: 'TCGA tumour groups', text: 'Breast cancer: basal-like vs luminal A tumours' },
  { kind: 'survival', title: 'Survival genes', text: 'Liver cancer (TCGA): genes linked to overall survival' },
  { kind: 'variants', title: 'Variants', text: 'rsIDs and VCF lines → genes and traits' },
  { kind: 'gwas', title: 'GWAS results', text: 'Summary statistics → loci, genes, traits' },
]

function ExamplesMenu({ onPick }: { onPick: (kind: string) => Promise<void> | void }) {
  const [busy, setBusy] = useState<string | null>(null)
  return (
    <details className="examples-menu">
      <summary className="btn btn-secondary btn-sm"><IconLabel icon="examples">Examples ▾</IconLabel></summary>
      <div className="examples-panel" role="menu">
        <p className="muted small">Load ready-made data from published studies for any analysis.</p>
        <div className="example-list">
          {WORKSPACE_EXAMPLES.map((e) => (
            <button key={e.kind} type="button" role="menuitem" className="example-mini" disabled={!!busy}
              onClick={async (ev) => {
                // React clears ev.currentTarget once the handler yields: keep the menu before awaiting.
                const menu = ev.currentTarget.closest('details') as HTMLDetailsElement | null
                setBusy(e.kind); try { await onPick(e.kind) } finally { setBusy(null); menu?.removeAttribute('open') } }}>
              <ConceptIcon name={e.kind} />
              <span><strong>{busy === e.kind ? 'Loading…' : e.title}</strong><span className="muted small">{e.text}</span></span>
            </button>
          ))}
        </div>
      </div>
    </details>
  )
}

type WorkspaceSection = 'input' | 'enrich' | 'regulators' | 'tools'
const SECTIONS: { id: WorkspaceSection; label: string; hint: string; icon: string }[] = [
  { id: 'input', label: 'Input', hint: 'Add gene lists: paste, plots, databases, variants; check a list', icon: 'upload' },
  { id: 'enrich', label: 'Enrichment', hint: 'ORA and GSEA of your lists, comparisons', icon: 'run' },
  { id: 'regulators', label: 'Regulators & drugs', hint: 'TFs, kinases, drugs, protein network', icon: 'regulators' },
  { id: 'tools', label: 'Gene tools', hint: 'Annotate, clean, filter, convert IDs, orthologs', icon: 'convert' },
]
const TOOLS: { action: QuickAction; title: string; text: string; icon: string }[] = [
  { action: 'convert', title: 'Convert IDs', text: 'Translate a list to Ensembl, Entrez, UniProt and other ID types (g:Convert).', icon: 'convert' },
  { action: 'orthologs', title: 'Find orthologs', text: 'Map a list to the matching genes of another organism (g:Orth).', icon: 'orthologs' },
  { action: 'annotate', title: 'Annotate a list', text: 'Current symbol, name, gene type, chromosome location, Ensembl and Entrez IDs of every gene; export as Excel.', icon: 'textmining' },
  { action: 'clean', title: 'Check and clean a list', text: 'Find IDs that are not recognised, outdated symbols and duplicates, and save a cleaned list.', icon: 'robust' },
  { action: 'filter', title: 'Filter a list', text: 'Keep genes by type (e.g. protein-coding only) or chromosome, drop placeholder names, and save the result.', icon: 'stats' },
]

/** Variant analyses of this workspace, with live progress; shown under the input options once there are any. */
function VariantsPanel({ ws }: { ws: string }) {
  const q = useQuery({
    queryKey: ['variant-analyses', ws],
    queryFn: () => api<{ id: string; name: string; status: string; inputCount: number; created: number; error?: string; progress?: JobProgress | null }[]>('/variants'),
    refetchInterval: (qq) => activeJobsDelay(`variants:${ws}`, qq.state.data ?? []),
  })
  const items = q.data ?? []
  if (!items.length) return null
  return (
    <section className="variant-analyses" aria-label="Your variant analyses">
      <div className="row between wrap">
        <h2 className="sec-subhead">Your variant analyses</h2>
        <Link className="btn btn-secondary btn-sm" to={`/w/${ws}/variants`}><IconLabel icon="variants">New variant analysis</IconLabel></Link>
      </div>
      <p className="muted small">Open a report to see the variants and save the genes they affect as a list.</p>
      <div className="run-grid">
        {items.map((a) => (
          <article key={a.id} className={`run-card sec-card${a.status === 'error' ? ' error' : ''}`}>
            <header className="run-card-head"><RenameTitle kind="variants" id={a.id} title={a.name} name={a.name} heading="h3" headingClassName="run-title" icon={<ConceptIcon name="variants" size={20} />} /></header>
            <p className="muted small">{plural(a.inputCount, 'variant')} · {new Date(a.created * 1000).toLocaleString()}</p>
            <div className="run-card-foot">
              {(a.status === 'queued' || a.status === 'running') && <ProgressBar progress={a.progress} status={a.status} />}
              {a.status === 'error' && <span className="text-danger small">{a.error}</span>}
              {a.status === 'complete' && <Link className="btn btn-primary btn-sm" to={`/w/${ws}/variants/${a.id}`}>Open report →</Link>}
            </div>
          </article>
        ))}
      </div>
    </section>
  )
}
