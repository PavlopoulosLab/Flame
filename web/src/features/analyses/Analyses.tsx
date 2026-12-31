import { useMemo, useRef, useState } from 'react'
import { useQuery } from '@tanstack/react-query'
import { useNavigate } from 'react-router-dom'
import { API_BASE, api, getWorkspaceId, saveText } from '../../api/client'
import type { AnalyteList } from '../../api/types'
import { NetworkGraph, Plot, type GraphEdge, type GraphNode, type NetworkHandle, type NetworkLegendItem } from '../../components/charts'
import { X2K_COLORS, X2K_LINK_COLORS, x2kLayout, type X2KKind } from '../../lib/x2kLayout'
import { Arena3DIcon, NormaIcon } from '../../components/ExternalIcons'
import { LayoutSelect, NamePlaceSelect, NetworkOptions } from '../../components/NetworkOptions'
import { useNetworkStyle } from '../../lib/networkStyle'
import { ConceptIcon } from '../../components/Icons'
import { DbLogo, dbKey } from '../../components/DbLogo'
import { ProgressBar } from '../../components/Progress'
import { CopyButton, EmptyState, ErrorNote, Field, GeneCardsLink, GeneChips, GeneList, Modal, Note, OpenExternalButton, OrganismPicker, Segmented } from '../../components/ui'
import { formatP, plural, toCsv } from '../../lib/format'
import { categorical, PaletteScope, usePaletteKey, usePaletteMode } from '../../lib/palette'
import { SaveDerived } from '../utilities/QuickActions'
import { useConfig, useCreateList } from '../../api/hooks'
import { count, ParamsBox, type ParamRow } from '../../components/ParamsBox'
import { saveXlsx, sheetsByCategory } from '../../lib/xlsx'
import {
  CISTARGET_TAXIDS, inheritedBackgroundLabel, KINASE_METHODS, negLog10P, startTask, TASK_INFO, taskTool, TF_METHODS, useTask, useTasks, type DrugResult, type DrugRow, type InheritedBackground, type KinaseMethod,
  type ModulesResult, type RegulatorResult, type RobustnessResult, type TaskType, type TfMethod,
} from './tasks'
import { genomeWarning } from '../background'
import { usePlainSelection } from '../../lib/imageExport'
import { useChartText } from '../../lib/chartText'
import { RenameTitle } from '../../components/RenameTitle'
const NO_IDS: string[] = []

type Tile = TaskType | 'ppi'
const TILES: Tile[] = ['tf', 'kinase', 'drugs', 'ppi']
/** The workspace tab an analysis is started from and listed in: the robustness check is under Input, the others under Regulators & drugs. */
export const taskSection = (type: string): 'input' | 'regulators' => (type === 'robustness' ? 'input' : 'regulators')
const PPI_INFO = { title: 'Protein network and modules', icon: 'ppi', tool: 'STRING', text: 'Known and predicted interactions among your proteins; find network modules and what each one does; select and save sub-networks.' }
// MSigDB has no current KEGG sets, so robustness checks cannot test KEGG.
export const ROBUST_SOURCES = ['GO:BP', 'GO:MF', 'GO:CC', 'REAC', 'WP', 'HALLMARK']
export const ROBUST_DEFAULT = ['GO:BP', 'REAC']

/**
 * "Regulators & drugs" section: analyses that go beyond term enrichment —
 * upstream regulators, drug signatures, cell types and network modules.
 * Each runs in the background with progress. With area="input" it is the
 * "Check a list" part of the Input tab, with the robustness check.
 */
export function AnalysesPanel({ lists, onPpi, onAddList, open, setOpen, onExample, area = 'regulators' }: {
  area?: 'input' | 'regulators'
  lists: AnalyteList[]; onPpi: () => void; onAddList: () => void; open: string | null; setOpen: (id: string | null) => void; onExample: (kind: string) => Promise<void> | void
}) {
  const tasks = useTasks()
  const [dialog, setDialog] = useState<TaskType | null>(null)
  const [exBusy, setExBusy] = useState<string | null>(null)
  const input = area === 'input'
  const items = (tasks.data ?? []).filter((t) => taskSection(t.type) === area)
  return (
    <section className={input ? 'stack' : 'sec-panel sec-regulators'} aria-label={input ? 'Check a list' : 'Regulators, drugs and more'}>
      {input ? (
        <div>
          <h2 className="sec-subhead">Check a list</h2>
          <p className="muted small">How solid is the enrichment of one of your lists?</p>
        </div>
      ) : <div className="page-header">
        <div><h1>Regulators, drugs and more</h1><p className="muted">Ask what controls your genes, which compounds could reverse a response, and how your proteins interact.</p></div>
      </div>}
      <div className="tool-grid-ws">
        {(input ? ['robustness' as const] : TILES).map((t) => {
          const info = t === 'ppi' ? PPI_INFO : TASK_INFO[t]
          // Transcription factors open without a list: the dialog can load an example list for each method.
          const needsList = t !== 'metabolites' && t !== 'tf'
          return (
            <div key={t} className="tool-tile-wrap">
              <button type="button" className="tool-tile" disabled={needsList && !lists.length}
                onClick={() => (t === 'ppi' ? onPpi() : setDialog(t))}>
                <ConceptIcon name={info.icon} size={36} />
                <strong>{info.title}</strong>
                <span className="muted small">{info.text}</span>
                {/* Kinases are ranked by KEA3 or X2K, transcription factors by ChEA3 or RcisTarget: show both tools */}
                {(() => {
                  const tools = t === 'kinase' ? ['KEA3', 'X2K'] : t === 'tf' ? ['ChEA3', 'RcisTarget'] : [info.tool]
                  return tools.some((x) => dbKey(x))
                    ? <span className="tile-tool small has-logo">{tools.map((x) => (dbKey(x) ? <DbLogo key={x} id={x} label={x} height={28} /> : <span key={x}>{x}</span>))}</span>
                    : <span className="tile-tool small">{tools.join(' · ')}</span>
                })()}
              </button>
              <button type="button" className="link-btn small tile-example" disabled={!!exBusy}
                onClick={async () => { setExBusy(t); try { await onExample(t) } finally { setExBusy(null) } }}>
                {exBusy === t ? 'Loading example…' : 'Try an example →'}
              </button>
            </div>
          )
        })}
      </div>
      {!input && !lists.length && <p className="muted small">Most analyses start from one of your lists. <button className="link-btn" onClick={onAddList}>Add a list</button> first, or use <em>Try an example</em> under any analysis.</p>}

      {(!input || items.length > 0) && <h2 className="sec-subhead">{input ? 'Your robustness checks' : 'Your analyses'}</h2>}
      {input && items.length === 0 ? null : items.length === 0 ? (
        <EmptyState title="No analyses yet"><p>Pick an analysis above. Results are kept with your workspace and included when you save the session.</p></EmptyState>
      ) : (
        <div className="run-grid">
          {items.map((t) => (
            <article key={t.id} className={`run-card sec-card${t.status === 'error' ? ' error' : ''}`}>
              <header className="run-card-head"><RenameTitle kind="analysis" id={t.id} title={t.label} name={t.name} autoTitle={t.autoLabel} heading="h3" headingClassName="run-title" icon={<ConceptIcon name={TASK_INFO[t.type]?.icon ?? 'run'} size={20} />} />
                <button className="icon-btn" aria-label={`Remove ${t.label}`} title="Remove this analysis"
                  onClick={() => api(`/analyses/${t.id}`, { method: 'DELETE' }).then(() => tasks.refetch())}>×</button></header>
              <p className="muted small">{TASK_INFO[t.type]?.title} · {taskTool(t)} · {new Date(t.started * 1000).toLocaleTimeString()}</p>
              <div className="run-card-foot">
                {t.status === 'running' && <ProgressBar progress={t.progress} status="running" />}
                {t.status === 'error' && <span className="text-danger small">{t.error}</span>}
                {t.status === 'complete' && <button className="btn btn-primary btn-sm" onClick={() => setOpen(t.id)}>Open →</button>}
              </div>
            </article>
          ))}
        </div>
      )}
      {dialog && <StartAnalysisDialog type={dialog} lists={lists} onClose={() => setDialog(null)} onStarted={(id) => { setDialog(null); setOpen(id) }} />}
      {open && <PaletteScope id="analysis"><TaskResultModal id={open} lists={lists} onClose={() => setOpen(null)} /></PaletteScope>}
    </section>
  )
}

// ---------------------------------------------------------------------------
// Start dialog
// ---------------------------------------------------------------------------
function ListSelect({ lists, value, onChange, label, allowNone }: { lists: AnalyteList[]; value: string; onChange: (v: string) => void; label: string; allowNone?: boolean }) {
  return (
    <Field label={label}>
      <select className="input" value={value} onChange={(e) => onChange(e.target.value)}>
        {allowNone && <option value="">— none —</option>}
        {lists.map((l) => <option key={l.id} value={l.id}>{l.name} ({l.size} · {l.organismName})</option>)}
      </select>
    </Field>
  )
}

export function StartAnalysisDialog({ type, lists, initialListId, onClose, onStarted }: {
  type: TaskType; lists: AnalyteList[]; initialListId?: string; onClose: () => void; onStarted: (id: string) => void
}) {
  const info = TASK_INFO[type]
  const guessUp = lists.find((l) => /\bup\b/i.test(l.name))?.id, guessDown = lists.find((l) => /\bdown\b/i.test(l.name))?.id
  const [listId, setListId] = useState(initialListId ?? lists[0]?.id ?? '')
  const [up, setUp] = useState(guessUp ?? lists[0]?.id ?? '')
  const [down, setDown] = useState(guessDown ?? '')
  const [kind, setKind] = useState<'chemical' | 'crispr'>('chemical')
  const [method, setMethod] = useState<KinaseMethod>('kea3')
  // Transcription factors: RcisTarget for a fly list, ChEA3 otherwise (follows the chosen list until changed by hand).
  const tfDefault = (id: string): TfMethod => (CISTARGET_TAXIDS.includes(lists.find((l) => l.id === id)?.organismTaxId ?? 0) ? 'rcistarget' : 'chea3')
  const [tfMethod, setTfMethod] = useState<TfMethod>(() => tfDefault(initialListId ?? lists[0]?.id ?? ''))
  const chooseList = (id: string) => { setListId(id); setTfMethod(tfDefault(id)); setBackground('') }
  const [score, setScore] = useState('700')
  const [sources, setSources] = useState<string[]>(ROBUST_DEFAULT)
  // Robustness: '' = inherit the background of the enrichment, 'genome', or a list id.
  const [background, setBackground] = useState('')
  const inherited = useQuery({
    queryKey: ['robustness-background', getWorkspaceId(), listId], enabled: type === 'robustness' && !!listId, staleTime: 0, retry: false,
    queryFn: () => api<InheritedBackground>(`/analyses/robustness-background?listId=${encodeURIComponent(listId)}`),
  })
  const [text, setText] = useState('')
  const [name, setName] = useState('Metabolites')
  const [organism, setOrganism] = useState(9606)
  const [busy, setBusy] = useState(false)
  const [err, setErr] = useState<unknown>(null)
  const [source, setSource] = useState<string | null>(null)
  const list = lists.find((l) => l.id === listId)
  const bgOptions = lists.filter((l) => l.id !== listId && l.organismTaxId === list?.organismTaxId)
  // The inherited and the chosen background, as list ids ('' = whole genome), to say when they differ.
  const inheritedId = inherited.data ? inherited.data.listId ?? '' : null
  const usedId = background === '' ? inheritedId : background === 'genome' ? '' : background
  const human = (id: string) => !id || lists.find((l) => l.id === id)?.organismTaxId === 9606
  const warn = type === 'tf' && tfMethod === 'rcistarget' ? (list && !CISTARGET_TAXIDS.includes(list.organismTaxId) ? 'RcisTarget in Flame covers Drosophila melanogaster lists. For a human list choose ChEA3.' : null)
    : type === 'tf' && list && list.organismTaxId !== 9606 ? (CISTARGET_TAXIDS.includes(list.organismTaxId)
      ? 'ChEA3 uses human gene symbols. Choose RcisTarget for this fly list, or map it to human orthologs first (Gene tools → Find orthologs).'
      : 'ChEA3 uses human gene symbols. Map the list to human orthologs first (Gene tools → Find orthologs).')
    : type === 'kinase' && list && list.organismTaxId !== 9606 ? 'This analysis uses human gene symbols. Map the list to human orthologs first (Gene tools → Find orthologs).'
    : type === 'drugs' && (!human(up) || !human(down)) ? 'LINCS L1000 signatures are human. Map the lists to human orthologs first.'
    : type === 'modules' && list && list.size > 500 ? 'STRING networks are limited to 500 proteins; use a shorter list.' : null
  // Transcription factors: each method loads its own example list (human for ChEA3, fly for RcisTarget) and selects it.
  const createList = useCreateList()
  const [exLoading, setExLoading] = useState(false)
  const loadTfExample = async () => {
    setErr(null); setExLoading(true)
    try {
      const l = tfMethod === 'rcistarget'
        ? await api<{ text: string; source?: string }>('/inputs/examples/fly_immune').then(async (ex) => {
          setSource(ex.source ?? null)
          return createList.mutateAsync({ name: 'Example fly infection-induced genes', text: ex.text, organismTaxId: 7227, uniqueName: true, meta: { source: 'example' } })
        })
        : await api<{ up: string[] }>('/inputs/examples/de_lists').then(async (d) => {
          setSource('The 200 genes raised by dexamethasone in airway smooth-muscle cells (Himes et al. 2014, PLoS One 9:e99625; GEO GSE52778).')
          return createList.mutateAsync({ name: 'Example up-regulated', ids: d.up, organismTaxId: 9606, uniqueName: true, meta: { source: 'example', method: 'volcano' } })
        })
      setListId(l.id)
    } catch (e) { setErr(e) } finally { setExLoading(false) }
  }
  const loadExample = () => api<{ text: string; source?: string }>('/inputs/examples/metabolites').then((r) => { setText(r.text); setName('Prostate cancer metabolites'); setSource(r.source ?? null) }).catch(setErr)
  const go = () => {
    setBusy(true); setErr(null)
    const body: Record<string, unknown> = { type }
    if (type === 'drugs') Object.assign(body, { upListId: up, downListId: down, kind })
    else if (type === 'metabolites') Object.assign(body, { text, name, organismTaxId: organism })
    else Object.assign(body, { listId })
    if (type === 'kinase') body.method = method
    if (type === 'tf') body.method = tfMethod
    if (type === 'modules') body.score = Number(score)
    if (type === 'robustness') Object.assign(body, { sources, ...(background ? { backgroundListId: background } : {}) })
    startTask(body).then((r) => onStarted(r.id)).catch(setErr).finally(() => setBusy(false))
  }
  const ready = type === 'robustness' ? !!listId && (!!background || !!inherited.data) : type === 'drugs' ? !!(up || down) && up !== down : type === 'metabolites' ? text.trim().split(/\n/).filter(Boolean).length >= 3 : !!listId
  return (
    <Modal title={info.title} subtitle={info.text} onClose={onClose} size="lg" palette={false}
      footer={<><button className="btn btn-ghost" onClick={onClose}>Cancel</button><button className="btn btn-primary" disabled={!ready || busy || !!warn} onClick={go}>{busy ? 'Starting…' : `Run ${type === 'kinase' ? KINASE_METHODS[method] : type === 'tf' ? TF_METHODS[tfMethod] : info.tool}`}</button></>}>
      <div className="stack">
        {type === 'drugs' ? (
          <>
            <div className="row wrap">
              <ListSelect lists={lists} value={up} onChange={setUp} label="Up-regulated genes" allowNone />
              <ListSelect lists={lists} value={down} onChange={setDown} label="Down-regulated genes" allowNone />
            </div>
            <Field label="Signatures"><Segmented label="Signature type" value={kind} onChange={setKind} options={[{ value: 'chemical', label: 'Compounds' }, { value: 'crispr', label: 'CRISPR knock-outs' }]} /></Field>
            <p className="muted small">Give both directions for the best result (e.g. the up and down lists from a volcano plot). <strong>Reverse</strong>: perturbations whose signature goes the opposite way, possible treatments. <strong>Mimic</strong>: perturbations that cause a similar response.</p>
          </>
        ) : type === 'metabolites' ? (
          <>
            <Field label="Metabolites or lipids" hint="One per line: names (sarcosine, L-proline), KEGG compound IDs (C00213) or ChEBI IDs (CHEBI:15611).">
              <textarea className="input mono" rows={8} value={text} onChange={(e) => setText(e.target.value)} placeholder={'sarcosine\nuracil\nkynurenine'} />
            </Field>
            <div className="row wrap">
              <button className="btn btn-ghost btn-sm" onClick={loadExample}>Load example</button>
              <a className="btn btn-ghost btn-sm" href={`${API_BASE}/inputs/examples/metabolites/file`}>Example file</a>
            </div>
            {source && <p className="muted small example-source">Example: {source}</p>}
            <div className="row wrap">
              <Field label="Name"><input className="input" value={name} maxLength={80} onChange={(e) => setName(e.target.value)} /></Field>
              <OrganismPicker value={organism} onChange={setOrganism} />
            </div>
            <p className="muted small">Compounds are matched to KEGG, then tested against the organism's KEGG pathways (hypergeometric test, BH). The result opens as an ordinary run, so tables, plots, themes and comparisons all work.</p>
          </>
        ) : (
          <ListSelect lists={lists} value={listId} onChange={chooseList} label="List" />
        )}
        {type === 'modules' && (
          <Field label="Minimum STRING score">
            <select className="input" value={score} onChange={(e) => setScore(e.target.value)}>
              <option value="900">Highest (0.900)</option><option value="700">High (0.700)</option><option value="400">Medium (0.400)</option>
            </select>
          </Field>
        )}
        {type === 'robustness' && (
          <Field label="Gene-set collections" hint="MSigDB versions of these databases, tested locally (fast).">
            <div className="row wrap">{ROBUST_SOURCES.map((s) => (
              <label key={s} className="chip-check"><input type="checkbox" checked={sources.includes(s)} onChange={() => setSources((c) => (c.includes(s) ? c.filter((x) => x !== s) : [...c, s]))} /> {s}</label>
            ))}</div>
          </Field>
        )}
        {type === 'robustness' && (
          <>
            <Field label="Background" hint="The check uses the same background as the enrichment, so both answer the same question.">
              <select className="input" value={background} onChange={(e) => setBackground(e.target.value)}>
                <option value="">{inherited.data ? inheritedBackgroundLabel(inherited.data) : inherited.error ? '— choose a background —' : 'Looking up the background of the enrichment…'}</option>
                <option value="genome">Whole genome (all genes of the chosen collections)</option>
                {bgOptions.length > 0 && <optgroup label="Your lists">{bgOptions.map((l) => <option key={l.id} value={l.id}>{l.name} ({l.size.toLocaleString()} IDs)</option>)}</optgroup>}
              </select>
            </Field>
            {!background && !!inherited.error && <ErrorNote error={inherited.error} />}
            {!background && !!inherited.data?.mixed.length && <Note kind="warning">Runs of this list used different backgrounds. The latest one is taken; {inherited.data.mixed.map((m) => `${m.run} used ${m.background}`).join('; ')}.</Note>}
            {inherited.data?.origin === 'run' && usedId !== inheritedId && <Note kind="warning">{inherited.data.run} used another background ({inherited.data.name ?? 'whole genome'}). This check will not describe the robustness of that run.</Note>}
            {usedId === '' && list && genomeWarning(list) !== null && <Note kind="warning">The list will be compared with the whole genome. {genomeWarning(list)} If it comes from an experiment, use the genes that were measured as the background: general terms can otherwise look stable.</Note>}
          </>
        )}
        {type === 'kinase' && (
          <Field label="Method">
            <Segmented label="Kinase method" value={method} onChange={setMethod}
              options={[{ value: 'kea3', label: 'KEA3: substrates in my list' }, { value: 'x2k', label: 'X2K: upstream of its transcription factors' }]} />
          </Field>
        )}
        {type === 'tf' && (
          <Field label="Method">
            <Segmented label="Transcription factor method" value={tfMethod} onChange={(m) => { setTfMethod(m); setSource(null) }}
              options={[{ value: 'chea3', label: 'ChEA3: human lists' }, { value: 'rcistarget', label: 'RcisTarget: fly lists (motifs)' }]} />
          </Field>
        )}
        {type === 'tf' && (
          <div className="stack-sm">
            <div className="row wrap">
              <button className="btn btn-ghost btn-sm" disabled={exLoading} onClick={loadTfExample}>
                {exLoading ? 'Loading example…' : tfMethod === 'rcistarget' ? 'Load fly example' : 'Load human example'}
              </button>
              {tfMethod === 'rcistarget' && <a className="btn btn-ghost btn-sm" href={`${API_BASE}/inputs/examples/fly_immune/file`}>Example file</a>}
            </div>
            {source && <p className="muted small example-source">Example: {source}{tfMethod === 'rcistarget'
              ? ' Relish (Rel), Dif and Dorsal (dl) should rank at the top.' : ' Glucocorticoid-response factors such as FOXO1, KLF15 and NR4A1 should rank high.'}</p>}
          </div>
        )}
        {(type === 'tf' || type === 'kinase') && <p className="muted small">{type === 'tf' ? (tfMethod === 'rcistarget'
          ? 'RcisTarget finds DNA motifs over-represented near the genes of your list (cisTarget dm6 database, Aerts lab) and links them to the transcription factors that bind them, directly or through orthology. The fly genes are used as they are (symbols, FlyBase IDs or CG numbers), so nothing is lost to ortholog mapping. The motif database (about 45 MB) is downloaded the first time.'
          : 'ChEA3 combines ChIP-seq targets (ENCODE, ReMap, literature), co-expression (GTEx, ARCHS4) and TF–gene co-occurrence; the integrated mean rank orders the factors.')
          : method === 'x2k' ? 'X2K (eXpression2Kinases) finds the transcription factors whose targets are enriched in your list (ChEA), connects them through protein interactions (Genes2Networks), and ranks the kinases whose substrates are enriched in that network (KEA). It suits expression signatures, such as the up-regulated genes of an experiment, where kinases rarely change at the RNA level.'
          : 'KEA3 combines kinase–substrate databases, protein interactions and co-expression; the integrated mean rank orders the kinases whose substrates and partners are in your list.'} Lists with 20–500 genes work best.</p>}
        {warn && <Note kind="warning">{warn}</Note>}
        <ErrorNote error={err} />
      </div>
    </Modal>
  )
}

// ---------------------------------------------------------------------------
// Result modal
// ---------------------------------------------------------------------------
const SCORE_LEVELS: Record<number, string> = { 150: 'Low', 400: 'Medium', 700: 'High', 900: 'Highest' }

/** The rows of an analysis's parameters box: what it was run on and with which settings (exported for tests). */
export function taskParamRows(type: TaskType, result: unknown, meta: Record<string, unknown>, tool: string, list: AnalyteList | undefined,
  label: string | undefined, started: number | undefined, organismLabel: (taxid: number) => string): ParamRow[] {
  const r = (result ?? {}) as Record<string, unknown>
  const num = (x: unknown) => (typeof x === 'number' && Number.isFinite(x) ? x : null)
  const listRow: ParamRow | null = list ? ['Input list', `${list.name} · ${count(list.size, 'ID')}`] : null
  const taxid = num(r.taxid) ?? num(meta.taxid) ?? list?.organismTaxId ?? null
  const rows: (ParamRow | null)[] = [['Analysis', TASK_INFO[type]?.title ?? type], ['Tool', tool]]
  if (type === 'tf' || type === 'kinase') {
    const queried = num(r.queried), total = num(r.total)
    const libs = Array.isArray(r.libraries) ? (r.libraries as unknown[]).map(String) : []
    rows.push(listRow, ['Organism', taxid ? organismLabel(taxid) : (r.species as string) ?? ''],
      queried != null ? ['Genes sent', total != null && total !== queried ? `${queried.toLocaleString()} of ${total.toLocaleString()}` : queried.toLocaleString()] : null,
      libs.length ? [libs.length === 1 ? 'Library' : `Libraries (${libs.length})`, libs.join('; ')] : null)
  } else if (type === 'drugs') {
    const kind = (r.kind ?? meta.kind) === 'crispr' ? 'CRISPR knock-outs' : 'Compounds'
    const up = num(r.upCount), down = num(r.downCount)
    const named = (name: unknown, n: number | null) => (name ? `${String(name)}${n != null ? ` · ${count(n, 'gene')}` : ''}` : n ? count(n, 'gene') : 'none')
    rows.push(['Up-regulated', named(meta.upList, up)], ['Down-regulated', named(meta.downList, down)], ['Organism', organismLabel(9606)],
      ['Signatures', kind], r.library ? ['Library', String(r.library)] : null)
  } else if (type === 'modules') {
    const score = num(r.score) ?? num(meta.score)
    rows.push(listRow, ['Organism', taxid ? organismLabel(taxid) : ''],
      ['Network', `STRING ${(r.networkType ?? meta.networkType) === 'physical' ? 'physical' : 'functional'} network`],
      score != null ? ['Interaction score', `${SCORE_LEVELS[score] ? `${SCORE_LEVELS[score]} ` : ''}(≥ ${(score / 1000).toFixed(3)})`] : null,
      ['Modules', `Louvain communities of ≥ ${num(r.minSize) ?? 4} proteins`],
      ['Module enrichment', `g:Profiler ${(Array.isArray(r.sources) ? (r.sources as unknown[]).map(String) : ['GO:BP', 'KEGG', 'REAC']).join(', ')} (FDR < 0.05)`],
      num(r.nodes) != null ? ['Network size', `${count(num(r.nodes)!, 'protein')}, ${count(num(r.edges) ?? 0, 'link')}`] : null)
  } else if (type === 'robustness') {
    const src = Array.isArray(meta.sources) ? (meta.sources as unknown[]).map(String) : []
    const fdr = num(r.fdr) ?? 0.05, frac = num(r.fraction) ?? 0.8
    rows.push(listRow, ['Organism', taxid ? organismLabel(taxid) : ''], src.length ? [src.length === 1 ? 'Source' : 'Sources', `MSigDB ${src.join(', ')}`] : null,
      ['Test', `Hypergeometric, FDR (BH) < ${fdr}`],
      num(r.nBoot) != null ? ['Subsamples', `${num(r.nBoot)} × ${Math.round(frac * 100)}% of the genes`] : null,
      num(r.nRandom) != null ? ['Random lists', `${num(r.nRandom)} of the same size`] : null,
      r.backgroundMode === 'custom' ? ['Background', `${String(r.backgroundList ?? 'Your list')} · ${count(num(r.backgroundSize) ?? 0, 'gene')}${meta.backgroundOrigin === 'run' ? ` (as in ${String(meta.backgroundRun)})` : ''}`]
        : ['Background', `Whole genome (all genes of these sets)${meta.backgroundOrigin === 'run' ? `, as in ${String(meta.backgroundRun)}` : ''}`],
      num(r.universe) != null ? ['Universe', `${count(num(r.universe)!, 'gene')} in the gene sets`] : null)
  }
  if (!list && type !== 'drugs' && label) rows.splice(2, 0, ['Title', label])
  rows.push(started ? ['Started', new Date(started * 1000).toLocaleString(undefined, { dateStyle: 'medium', timeStyle: 'short' })] : null)
  return rows.filter((x): x is ParamRow => !!x && x[1] !== '')
}

export function TaskResultModal({ id, lists, onClose }: { id: string; lists: AnalyteList[]; onClose: () => void }) {
  const q = useTask<unknown>(id)
  usePaletteKey(q.data?.type ?? '')
  const summary = useTasks().data?.find((t) => t.id === id)
  const navigate = useNavigate()
  const st = q.data
  const info = st ? TASK_INFO[st.type] : null
  const taxid = (st?.type === 'modules' || st?.type === 'robustness') ? lists.find((l) => l.id === summary?.listId)?.organismTaxId : 9606
  // While it runs or after an error there is no result yet: the method it was started with names the tool (X2K, not KEA3).
  const tool = (st?.result as { tool?: string } | null | undefined)?.tool ?? (st ? taskTool({ type: st.type, meta: st.meta ?? summary?.meta }) : undefined) ?? info?.tool
  const { data: config } = useConfig()
  const organismLabel = (taxid: number) => (config?.commonOrganisms.find((o) => Number(o.value) === taxid)?.label ?? `NCBI taxonomy ${taxid}`).replace(/ \[NCBI.*$/, '')
  return (
    <Modal title={info?.title ?? 'Analysis'} subtitle={info ? `${tool} · ${info.text}` : undefined} size="xl" onClose={onClose} palette={st?.status === 'complete'}>
      {q.error ? <ErrorNote error={q.error} /> : !st || st.status === 'running' ? (
        <div className="stack"><ProgressBar progress={st?.progress} status="running" /><p className="muted small">You can close this window; the analysis keeps running and appears under “Your analyses”.</p></div>
      ) : st.status === 'error' ? (
        <ErrorNote error={new Error(st.error ?? 'The analysis failed.')} />
      ) : st.runId ? (
        <div className="stack">
          <Note kind="success">The metabolite enrichment is ready and was added to your enrichment runs.</Note>
          <button className="btn btn-primary" onClick={() => navigate(`/w/${getWorkspaceId()}/runs/${st.runId}`)}>Open results →</button>
        </div>
      ) : (
        <div className="task-result">
          <div className="task-result-main">
            {st.type === 'tf' || st.type === 'kinase' ? <RegulatorsView r={st.result as RegulatorResult} onDone={onClose} taskId={id} />
              : st.type === 'drugs' ? <DrugsView r={st.result as DrugResult} />
              : st.type === 'modules' ? <ModulesView r={st.result as ModulesResult} taxid={taxid ?? 9606} onDone={onClose} />
              : st.type === 'robustness' ? <RobustnessView r={st.result as RobustnessResult} />
              : null}
          </div>
          <ParamsBox rows={taskParamRows(st.type, st.result, { ...(summary?.meta ?? {}), ...(st.meta ?? {}) }, tool ?? '',
            lists.find((l) => l.id === summary?.listId), summary?.label, summary?.started, organismLabel)} />
        </div>
      )}
    </Modal>
  )
}

const ALL_FACTORS = 1e6

function RegulatorsView({ r, onDone, taskId }: { r: RegulatorResult; onDone: () => void; taskId?: string }) {
  const [sel, setSel] = useState<string[]>([])
  const selV = usePlainSelection(sel, NO_IDS) // none while an image is exported without highlighting
  const [limit, setLimit] = useState(25)
  // RcisTarget: factors linked to a motif only through a similar motif (low confidence) are many; shown on request.
  const rcis = r.method === 'rcistarget'
  const [withLow, setWithLow] = useState(() => rcis && !r.regulators.some((x) => x.confidence !== 'low'))
  const shown = rcis && !withLow ? r.regulators.filter((x) => x.confidence !== 'low') : r.regulators
  const pos = (x: { rank: number }, i: number) => (rcis ? i + 1 : x.rank)   // ranks among the factors shown
  const top = shown.slice(0, limit)
  // Every factor found with the chosen annotations, including low-confidence ones the server did not send.
  const found = r.factorsFound ? r.factorsFound.high + (withLow ? r.factorsFound.low : 0) : shown.length
  const taxid = r.taxid ?? 9606
  const human = taxid === 9606
  const genes = [...new Set(r.regulators.filter((x) => sel.includes(x.name)).flatMap((x) => x.overlap))]
  const what = r.kind === 'tf' ? 'transcription factor' : 'kinase'
  const Name = r.kind === 'tf' ? 'Transcription factor' : 'Kinase'
  // X2K ranks by P-value, and its overlap is the kinase's substrates in the network, not genes of the list.
  const x2k = r.method === 'x2k'
  const scoreLabel = r.scoreLabel ?? 'Mean rank'
  const overlapLabel = r.overlapLabel ?? 'genes of your list'
  const showScore = (v: number) => (x2k ? formatP(v) : String(v))
  const confText = (c?: string) => (c === 'low' ? 'motif similarity' : 'direct or orthology')
  const evidence = rcis ? 'Motifs' : 'Evidence libraries'
  const rows = shown.map((x, i) => ({ rank: pos(x, i), name: x.name, score: x.score, ...(rcis ? { annotation: confText(x.confidence) } : {}),
    libraries: x.libraries.map((l) => `${l.library}:${l.rank}`).join('; '), genes: x.overlap.join(', ') }))
  const cols = ['rank', 'name', 'score', ...(rcis ? ['annotation'] : []), ...(x2k ? [] : ['libraries']), 'genes'].map((k) => ({ key: k,
    label: k === 'score' ? (x2k ? 'pvalue' : rcis ? 'NES' : 'score') : k === 'genes' && x2k ? 'substrates' : k === 'libraries' && rcis ? 'motifs' : k }))
  const sheets = [{ name: r.kind === 'tf' ? 'Transcription factors' : 'Kinases', rows: shown.map((x, i) => ({
    Rank: pos(x, i), [Name]: x.name, [scoreLabel]: x.score, ...(rcis ? { 'Motif annotation': confText(x.confidence) } : {}),
    [x2k ? 'Substrates in the network' : 'Genes of your list']: x.overlap.length,
    [x2k ? 'Substrates' : 'Genes']: x.overlap.join(', '), ...(x2k ? {} : { [evidence]: x.libraries.map((l) => `${l.library} (${l.rank})`).join('; ') }) })) }]
  if (rcis && r.motifs?.length) sheets.push({ name: 'Motifs', rows: r.motifs.map((m) => ({ Rank: m.rank, Motif: m.motif, NES: m.nes, AUC: m.auc,
    'Factors (direct or orthology)': m.tfHigh.join(', '), 'Factors (motif similarity)': m.tfLow.join(', '), 'Genes of your list': m.genes.length, Genes: m.genes.join(', ') })) as never })
  if (x2k && r.tfs?.length) sheets.push({ name: 'Transcription factors (ChEA)', rows: r.tfs.map((t) => ({ Rank: t.rank, 'Transcription factor': t.name, Library: t.source, 'P-value': t.pvalue, 'Targets in your list': t.targets.length, Targets: t.targets.join(', ') })) as never })
  if (x2k && r.network?.edges.length) sheets.push({ name: 'Network', rows: r.network.edges.map((e) => ({ From: e.from, To: e.to })) as never })
  return (
    <div className="stack">
      <p className="small">{r.note} {r.queried.toLocaleString('en-US')} {r.queried === 1 ? 'gene' : 'genes'} queried{r.total != null && r.total > r.queried ? ` of ${r.total.toLocaleString('en-US')} entries in the list` : ''}.
        {r.dropped?.length ? <> <CopyButton label={`Copy the ${r.dropped.length.toLocaleString('en-US')} left out`} text={r.dropped.join('\n')} /></> : null}</p>
      <div className="toolbar">
        <label>Show <select className="input input-sm" value={limit} onChange={(e) => setLimit(Number(e.target.value))}>{[15, 25, 40, 60].map((n) => <option key={n} value={n}>top {n}</option>)}{rcis && <option value={ALL_FACTORS}>all</option>}</select></label>
        {rcis && <span className="muted small">{top.length.toLocaleString('en-US')} of {found.toLocaleString('en-US')} factors shown{found > shown.length ? ` (${shown.length.toLocaleString('en-US')} kept)` : ''}</span>}
        {rcis && <label className="chip-check" title="Factors whose only link to an enriched motif is a similar motif (lower confidence)"><input type="checkbox" checked={withLow} onChange={(e) => setWithLow(e.target.checked)} /> Include motif-similarity annotations</label>}
        <span className="muted small">Drag a box over bars (or click) to select {what}s; their {x2k ? 'substrates in the network' : 'target genes from your list'} appear below.</span>
        <span className="toolbar-spacer" />
        <CopyButton label="Copy names" text={top.map((x) => x.name).join('\n')} />
        <button className="btn btn-ghost btn-sm" onClick={() => saveXlsx(sheets, `flame_${r.tool.toLowerCase()}.xlsx`)}>Excel</button>
        <button className="btn btn-ghost btn-sm" onClick={() => saveText(toCsv(rows, cols), `flame_${r.tool.toLowerCase()}.csv`, 'text/csv')}>CSV</button>
      </div>
      <Plot colorKey="flame_analysis_top" height={Math.max(300, top.length * 20 + 80)} onSelect={(ids, add) => setSel((c) => (add ? [...new Set([...c, ...ids])] : ids))} data={[x2k ? {
        type: 'bar', orientation: 'h', y: top.map((x) => x.name), x: top.map((x) => negLog10P(x.score)), customdata: top.map((x) => x.name),
        hovertext: top.map((x) => `${x.name}<br>P = ${formatP(x.score)} · ${x.overlap.length} substrates in the network`),
        marker: { color: top.map((x) => (selV.includes(x.name) ? '#e11d48' : x.overlap.length)), colorscale: 'Viridis', showscale: !selV.length, colorbar: { title: { text: 'substrates' } } },
        text: top.map((x) => `#${x.rank}`), textposition: 'outside',
        hovertemplate: '%{hovertext}<extra></extra>',
      } as never : rcis ? {
        type: 'bar', orientation: 'h', y: top.map((x) => x.name), x: top.map((x) => x.overlap.length), customdata: top.map((x) => x.name),
        hovertext: top.map((x) => `${x.name}<br>${x.overlap.length} genes of your list · NES ${x.score} · ${plural(x.libraries.length, 'motif')} (${confText(x.confidence)})`),
        marker: { color: top.map((x) => (selV.includes(x.name) ? '#e11d48' : x.score)), colorscale: 'Viridis', showscale: !selV.length, colorbar: { title: { text: 'NES' } } },
        text: top.map((x, i) => `#${pos(x, i)}`), textposition: 'outside',
        hovertemplate: '%{hovertext}<extra></extra>',
      } as never : {
        type: 'bar', orientation: 'h', y: top.map((x) => x.name), x: top.map((x) => x.overlap.length), customdata: top.map((x) => x.name),
        // The score comes from the data: a selected bar's marker colour is a hex code, not its mean rank.
        hovertext: top.map((x) => `${x.name}<br>${x.overlap.length} genes of your list · mean rank ${x.score}`),
        marker: { color: top.map((x) => (selV.includes(x.name) ? '#e11d48' : x.score)), colorscale: 'Viridis', reversescale: true, showscale: !selV.length, colorbar: { title: { text: 'mean rank' } } },
        text: top.map((x) => `#${x.rank}`), textposition: 'outside',
        hovertemplate: '%{hovertext}<extra></extra>',
      } as never]} layout={{ yaxis: { autorange: 'reversed', automargin: true }, xaxis: { title: { text: x2k ? '−log10 P (KEA)' : 'genes of your list with evidence' } }, margin: { l: 90, r: 40, t: 10, b: 50 } }} />
      {sel.length > 0 && (
        <div className="chart-card stack-sm">
          <div className="row wrap between">
            <strong>{sel.join(', ')}</strong>
            <span className="row"><CopyButton label="Copy names" text={sel.join('\n')} /><CopyButton label={x2k ? 'Copy substrates' : 'Copy target genes'} text={genes.join('\n')} /><button className="btn btn-ghost btn-sm" onClick={() => setSel([])}>Clear</button></span>
          </div>
          <p className="small">{x2k ? `${plural(genes.length, 'substrate')} in the X2K network (click for GeneCards):` : `${plural(genes.length, 'target gene')} in your list${human ? ' (click for GeneCards)' : ''}:`}</p>
          <GeneChips genes={genes} taxid={taxid} max={80} />
          <SaveDerived ids={genes} defaultName={`${x2k ? 'Substrates' : 'Targets'} of ${sel.slice(0, 3).join(', ')}${sel.length > 3 ? '…' : ''}`} taxid={taxid} idFormat="USERINPUT" meta={{ method: r.tool, regulators: sel }} onDone={onDone} />
        </div>
      )}
      <div className="table-scroll"><table className="table compact">
        <thead><tr><th>Rank</th><th>{Name}</th><th>{scoreLabel}</th>{rcis && <th>Motif annotation</th>}{!x2k && <th>{evidence} (rank)</th>}<th>{x2k ? 'Substrates in the network' : 'Genes of your list'}</th></tr></thead>
        <tbody>{top.map((x, i) => (
          <tr key={x.name} className={`clickable${sel.includes(x.name) ? ' selected' : ''}`} onClick={(e) => setSel((c) => (e.shiftKey ? [...new Set([...c, x.name])] : [x.name]))}>
            <td>{pos(x, i)}</td><td><strong><GeneCardsLink gene={x.name} taxid={taxid} /></strong></td><td>{showScore(x.score)}</td>
            {rcis && <td className="small">{confText(x.confidence)}</td>}
            {!x2k && <td><span className="row wrap">{(rcis ? x.libraries.slice(0, 3) : x.libraries).map((l) => <span key={l.library} className="src-chip">{l.library} {l.rank}</span>)}
              {rcis && x.libraries.length > 3 && <span className="muted small">+{x.libraries.length - 3} more</span>}</span></td>}
            <td className="small">{x.overlap.length} <CopyButton compact title={`Copy the ${overlapLabel} of ${x.name}`} text={x.overlap.join('\n')} /></td>
          </tr>
        ))}</tbody>
      </table></div>
      {x2k && <X2KDetails r={r} taskId={taskId} />}
      <p className="muted small">{r.citation}</p>
    </div>
  )
}

/** X2K's first two steps: the transcription factors of the list and the network that links them to the kinases. */
/** Kinases, factors and the `top` connecting proteins with the most links to them (0 = all; equal numbers of links by name). */
export function topConnecting<N extends { id: string; type: string }>(nodes: N[], edges: { from: string; to: string }[], top: number): N[] {
  if (!top) return nodes
  const key = (n: N) => n.type === 'tf' || n.type === 'kinase', kind = new Map(nodes.map((n) => [n.id, key(n)])), links = new Map<string, number>()
  for (const e of edges) for (const [a, b] of [[e.from, e.to], [e.to, e.from]]) if (kind.get(a) === false && kind.get(b)) links.set(a, (links.get(a) ?? 0) + 1)
  const keep = new Set(nodes.filter((n) => !key(n)).sort((a, b) => (links.get(b.id) ?? 0) - (links.get(a.id) ?? 0) || a.id.localeCompare(b.id)).slice(0, top).map((n) => n.id))
  return nodes.filter((n) => key(n) || keep.has(n.id))
}

function X2KDetails({ r, taskId }: { r: RegulatorResult; taskId?: string }) {
  const [picked, setPicked] = useState<string[]>([])
  // Off at first, as on the X2K page; ticked, the genes of the list the factors target are added under them.
  const [withGenes, setWithGenes] = useState(false)
  // Large networks: only the connecting proteins with the most links to kinases and factors (0 = all).
  const [topOther, setTopOther] = useState(0)
  const net = useRef<NetworkHandle | null>(null)
  // Opens in the X2K page's own layout (kinases above, factors below); every other layout stays in the list.
  const x2kStyle = useNetworkStyle('x2k-layout', { engine: 'precomputed', labelSize: 14 })
  // X2K's own colours, also used in NORMA and Arena3D: one per kind of protein.
  const TYPE_COLOR: Record<string, string> = X2K_COLORS
  // Levels of the hierarchical layout, in X2K's order: kinases act through connecting proteins on the factors, which target your genes.
  const LEVEL: Record<string, number> = { kinase: 0, other: 1, tf: 2, gene: 3 }
  const X2K_ROW = 16
  const graph = useMemo(() => {
    const net = r.network ?? { nodes: [], edges: [] }
    // One node per protein and one edge per pair, also for results saved before the server merged them.
    const seen = new Set<string>(), pairs = new Set<string>()
    const all = net.nodes.filter((n) => !seen.has(n.id) && !!seen.add(n.id))
    const nodes = topConnecting(all, net.edges, topOther)
    seen.clear(); nodes.forEach((n) => seen.add(n.id))
    const edges = net.edges.filter((e) => { const k = [e.from, e.to].sort().join('\r'); return e.from !== e.to && seen.has(e.from) && seen.has(e.to) && !pairs.has(k) && !!pairs.add(k) })
    const kindOf = new Map(nodes.map((n) => [n.id, n.type]))
    const gNodes: (GraphNode & { level: number; kind: X2KKind })[] = nodes.map((n) => ({ id: n.id, label: n.label, color: TYPE_COLOR[n.type] ?? TYPE_COLOR.other, shape: 'dot', level: LEVEL[n.type] ?? 1,
      kind: (n.type === 'tf' || n.type === 'kinase' ? n.type : 'other') as X2KKind,
      title: `${n.label} · ${n.type === 'tf' ? 'transcription factor' : n.type === 'kinase' ? 'kinase' : 'connecting protein'}` }))
    // As on the X2K page: a link from a kinase is a phosphorylation (green), the others protein interactions (grey).
    const gEdges: GraphEdge[] = edges.map((e, i) => {
      const phos = kindOf.get(e.from) === 'kinase' || kindOf.get(e.to) === 'kinase'
      return { id: `e${i}`, from: e.from, to: e.to, color: phos ? X2K_LINK_COLORS.phosphorylation : X2K_LINK_COLORS.ppi, width: 1, title: phos ? 'Phosphorylation (KEA)' : 'Protein interaction (Genes2Networks)' }
    })
    // The genes of the list that the factors drawn here target (ChEA), linked to their factor.
    if (withGenes) {
      const byLabel = new Map(nodes.map((n) => [n.label, n.id]))
      const added = new Set<string>()
      for (const t of r.tfs ?? []) {
        if (!seen.has(t.source)) continue
        for (const g of t.targets) {
          const id = byLabel.get(g) ?? `gene:${g}`
          if (id === t.source) continue
          if (!byLabel.has(g) && !added.has(g)) { added.add(g); gNodes.push({ id, label: g, color: TYPE_COLOR.gene, shape: 'dot', level: LEVEL.gene, kind: 'gene', title: `${g} · gene of your list (target of a transcription factor)` }) }
          gEdges.push({ id: `t${gEdges.length}`, from: t.source, to: id, color: X2K_LINK_COLORS.target, width: 1, title: 'Target in your list (ChEA)' })
        }
      }
    }
    // In the hierarchical layout a kind with many proteins wraps over several rows, so the picture stays readable.
    const kindLevel = gNodes.map((n) => n.level)
    let row = 0
    for (const lv of [0, 1, 2, 3]) {
      const same = gNodes.filter((_, i) => kindLevel[i] === lv)
      same.forEach((n, i) => { n.level = row + Math.floor(i / X2K_ROW) })
      row += Math.ceil(same.length / X2K_ROW)
    }
    // The X2K layout (the "X2K layout" entry of the Layout list) and X2K's node sizes, which grow with the number of links.
    const pos = x2kLayout(gNodes.map((n) => ({ id: n.id, kind: n.kind })), gEdges)
    for (const n of gNodes) { const p = pos[n.id]; if (p) { n.x = p.x; n.y = p.y; n.size = p.r } }
    return { nodes: gNodes.map(({ kind: _k, ...n }) => n), edges: gEdges }
    // eslint-disable-next-line react-hooks/exhaustive-deps
  }, [r, withGenes, topOther])
  const nOther = (r.network?.nodes ?? []).filter((n) => n.type !== 'tf' && n.type !== 'kinase').length
  const legend: NetworkLegendItem[] = [
    { kind: 'node', label: 'Transcription factor', color: TYPE_COLOR.tf }, { kind: 'node', label: 'Connecting protein', color: TYPE_COLOR.other },
    { kind: 'node', label: 'Kinase', color: TYPE_COLOR.kinase }, ...(withGenes ? [{ kind: 'node' as const, label: 'Your genes', color: TYPE_COLOR.gene }] : []),
    { kind: 'link', label: 'Phosphorylation', color: X2K_LINK_COLORS.phosphorylation }, { kind: 'link', label: 'PPI', color: X2K_LINK_COLORS.ppi },
    ...(withGenes ? [{ kind: 'link' as const, label: 'Target (ChEA)', color: X2K_LINK_COLORS.target }] : []),
  ]
  return (
    <div className="stack">
      {graph.nodes.length > 0 && (
        <div className="chart-card stack-sm">
          <p className="muted small">
            Kinases (top) act on the proteins that connect the transcription factors (bottom) whose targets are enriched in your list
            {withGenes && <>; under them, the genes of your list they target</>}. {plural(graph.nodes.length, 'node')}, {plural(graph.edges.length, 'link')}.
          </p>
          <div className="toolbar">
            <label>Layout <LayoutSelect style={x2kStyle.style} onChange={x2kStyle.setStyle}
              staticLayouts={[{ value: 'x2k', label: 'X2K layout (as on the X2K page)' }]} staticLayout="x2k" /></label>
            <label>Names <NamePlaceSelect style={x2kStyle.style} onChange={x2kStyle.setStyle} /></label>
            <label title="Size of the node names (also in Network style)">Name size <input type="range" min={6} max={32} step={1} value={x2kStyle.style.labelSize} aria-label="Name size"
              onChange={(e) => x2kStyle.setStyle({ ...x2kStyle.style, labelSize: Number(e.target.value) })} /> <span className="muted small">{x2kStyle.style.labelSize}</span></label>
            <NetworkOptions style={x2kStyle.style} onChange={x2kStyle.setStyle} onReset={x2kStyle.reset} handle={net} />
            <label className="check small" title="Add the genes of your list that the transcription factors target (ChEA), here and in the exports">
              <input type="checkbox" checked={withGenes} onChange={(e) => setWithGenes(e.target.checked)} /> Your genes</label>
            <label className="small" title="Draw every connecting protein, or only those with the most links to kinases and transcription factors">Connecting proteins <select className="input input-sm" aria-label="Connecting proteins" value={topOther} onChange={(e) => setTopOther(Number(e.target.value))}>
              <option value={0}>all ({nOther})</option>{[10, 15, 20, 30, 50].filter((k) => k < nOther).map((k) => <option key={k} value={k}>top {k}</option>)}</select></label>
            <span className="toolbar-spacer" />
            {taskId && <>
              <OpenExternalButton path={`/analyses/${encodeURIComponent(taskId)}/norma`} label="NORMA" caption="groups in these colours" icon={<NormaIcon />}
                title="Open in NORMA: grouped by kind in these colours, with groupings by kinase substrates and by transcription factor targets"
                body={{ targets: withGenes }} />
              <OpenExternalButton path={`/analyses/${encodeURIComponent(taskId)}/arena3d`} label="Arena3D" caption="one layer per kind" icon={<Arena3DIcon />}
                title="Open in Arena3D: transcription factors, connecting proteins, kinases and your genes as 3D layers"
                body={{ targets: withGenes }} />
            </>}
          </div>
          <NetworkGraph nodes={graph.nodes} edges={graph.edges} height={460} selected={picked} onSelect={(ids) => setPicked(ids)} handleRef={net} style={x2kStyle.style}
            exportName="flame_x2k_network" title="X2K network" legend={legend} />
        </div>
      )}
      {!!r.tfs?.length && (
        <div className="stack-sm">
          <strong>Transcription factors (first step, ChEA)</strong>
          <div className="table-scroll"><table className="table compact">
            <thead><tr><th>Rank</th><th>Transcription factor</th><th>Library</th><th>P-value</th><th>Targets in your list</th></tr></thead>
            <tbody>{r.tfs.map((t) => (
              <tr key={t.source}><td>{t.rank}</td><td><strong><GeneCardsLink gene={t.name} /></strong></td><td className="small">{t.source.replace(/^[^_]+_/, '')}</td>
                <td>{formatP(t.pvalue)}</td><td className="small">{t.targets.length} <CopyButton compact title={`Copy the targets of ${t.name}`} text={t.targets.join('\n')} /> {t.targets.slice(0, 8).join(', ')}{t.targets.length > 8 ? '…' : ''}</td></tr>
            ))}</tbody>
          </table></div>
        </div>
      )}
    </div>
  )
}

interface HighlightGroup { label: string; names: string; color: string }
/** Does a compound belong to a group? A typed name matches the whole name of the compound, in any case. */
export const inGroup = (agent: string, names: string) => names.split(/[,;\n]/).map((s) => s.trim().toLowerCase()).filter(Boolean).includes(agent.trim().toLowerCase())

function DrugsView({ r }: { r: DrugResult }) {
  const [dir, setDir] = useState<'reverse' | 'mimic'>(r.reverse.length ? 'reverse' : 'mimic')
  // A bar needs at least the height of its own name, or the chart drops every second compound.
  const rowH = Math.max(20, Math.round((useChartText().yTick.size || 12) * 1.8))
  const [sel, setSel] = useState<string | null>(null)
  const selV = usePlainSelection(sel, null) // none while an image is exported without highlighting
  const [limit, setLimit] = useState(30)
  const [groups, setGroups] = useState<HighlightGroup[]>([])
  const rows = (dir === 'reverse' ? r.reverse : r.mimic).slice(0, limit)
  const lit = groups.filter((g) => g.names.trim())
  const groupOf = (agent: string) => lit.findIndex((g) => inGroup(agent, g.names))
  const picked = rows.find((x) => x.agent === sel)
  // Results saved before the server fix can hold a single gene as a bare string: always work with an array.
  const genesIn = (x: DrugRow, d: 'mimic' | 'reverse') => { const g: unknown = d === 'reverse' ? x.genesReverse : x.genesMimic; return Array.isArray(g) ? (g as string[]) : g ? [String(g)] : [] }
  const genesOf = (x: DrugRow) => genesIn(x, dir === 'reverse' ? 'reverse' : 'mimic')
  const exp = rows.map((x) => ({ agent: x.agent, score: x[dir], up_genes_p: dir === 'reverse' ? x.upInDown : x.upInUp, down_genes_p: dir === 'reverse' ? x.downInUp : x.downInDown, genes: genesOf(x).join(', ') }))
  return (
    <div className="stack">
      <div className="toolbar">
        <Segmented label="Direction" value={dir} onChange={(v) => { setDir(v); setSel(null) }} options={[{ value: 'reverse', label: `Reverse (${r.reverse.length})` }, { value: 'mimic', label: `Mimic (${r.mimic.length})` }]} />
        <select className="input input-sm" aria-label="Number of bars" value={limit} onChange={(e) => setLimit(Number(e.target.value))}>{[10, 15, 20, 30].map((k) => <option key={k} value={k}>top {k}</option>)}</select>
        <button type="button" className="btn btn-ghost btn-sm" title="Give the bars of compounds you name their own colour" onClick={() => setGroups((g) => [...g, { label: '', names: '', color: ['#C2410C', '#0F766E', '#6D28D9', '#B45309'][g.length % 4] }])}>+ Highlight</button>
        <span className="muted small">{r.library} · {r.upCount} up / {r.downCount} down genes</span>
        <span className="toolbar-spacer" />
        <CopyButton label="Copy names" text={rows.map((x) => x.agent).join('\n')} />
        <button className="btn btn-ghost btn-sm" title="Excel workbook: one sheet for compounds that reverse the signature, one for those that mimic it" onClick={() => saveXlsx(
          (['reverse', 'mimic'] as const).map((d) => ({ name: d === 'reverse' ? 'Reverse' : 'Mimic', rows: r[d].map((x) => ({
            [r.kind === 'crispr' ? 'Knock-out' : 'Compound']: x.agent, Score: x[d],
            'Up genes, adj. p': d === 'reverse' ? x.upInDown ?? '' : x.upInUp ?? '', 'Down genes, adj. p': d === 'reverse' ? x.downInUp ?? '' : x.downInDown ?? '',
            Genes: genesIn(x, d === 'reverse' ? 'reverse' : 'mimic').join(', ') })) })), 'flame_lincs_signatures.xlsx')}>Excel</button>
        <button className="btn btn-ghost btn-sm" onClick={() => saveText(toCsv(exp, Object.keys(exp[0] ?? {}).map((k) => ({ key: k, label: k }))), `flame_lincs_${dir}.csv`, 'text/csv')}>CSV</button>
      </div>
      {groups.map((g, i) => (
        <div className="row wrap" key={i} role="group" aria-label={`Highlighted group ${i + 1}`}>
          <input className="input input-sm" aria-label="Group name (legend)" placeholder="Group name" value={g.label} onChange={(e) => setGroups((x) => x.map((y, j) => (j === i ? { ...y, label: e.target.value } : y)))} />
          <input className="input input-sm" style={{ minWidth: 320 }} aria-label="Names to highlight" placeholder="Names, separated by commas" value={g.names} onChange={(e) => setGroups((x) => x.map((y, j) => (j === i ? { ...y, names: e.target.value } : y)))} />
          <input type="color" aria-label="Highlight colour" value={g.color} onChange={(e) => setGroups((x) => x.map((y, j) => (j === i ? { ...y, color: e.target.value } : y)))} />
          <button type="button" className="btn btn-ghost btn-sm" onClick={() => setGroups((x) => x.filter((_, j) => j !== i))}>Remove</button>
        </div>
      ))}
      {rows.length === 0 ? <Note kind="info">No signature {dir === 'reverse' ? 'reverses' : 'mimics'} this response significantly.</Note> : (
        <Plot colorKey="flame_analysis_rows" height={Math.max(300, rows.length * rowH + 80)} onSelect={(ids) => setSel(ids[0] ?? null)} data={(lit.length ? [...lit.map((g, k) => ({ k, name: g.label.trim() || `Group ${k + 1}`, color: g.color })), { k: -1, name: 'Other', color: '#B6BCC6' }] : [{ k: -1, name: '', color: dir === 'reverse' ? '#2563eb' : '#e11d48' }]).map((s) => {
          const own = rows.filter((x) => (lit.length ? groupOf(x.agent) : -1) === s.k)
          return { type: 'bar', orientation: 'h', name: s.name, showlegend: lit.length > 0, y: own.map((x) => x.agent), x: own.map((x) => x[dir]), customdata: own.map((x) => x.agent),
            marker: { color: own.map((x) => (x.agent === selV ? '#f97316' : s.color)) }, hovertemplate: '%{y}<br>score %{x}<extra></extra>' }
        }) as never} layout={{ barmode: 'overlay', legend: { orientation: 'h', y: -0.15 }, yaxis: { autorange: 'reversed', automargin: true, tickmode: 'linear', dtick: 1, categoryorder: 'array', categoryarray: rows.map((x) => x.agent) }, xaxis: { title: { text: `${dir} score (−log10 adj. p, up + down)` } }, margin: { l: 160, r: 20, t: 10, b: 50 } }} />
      )}
      {picked && (
        <div className="chart-card stack-sm">
          <div className="row between wrap"><strong>{picked.agent}</strong><CopyButton label="Copy genes" text={genesOf(picked).join('\n')} /></div>
          <p className="small">
            Up genes: {formatP(dir === 'reverse' ? picked.upInDown : picked.upInUp)} in its {dir === 'reverse' ? 'down' : 'up'} signature ·
            Down genes: {formatP(dir === 'reverse' ? picked.downInUp : picked.downInDown)} in its {dir === 'reverse' ? 'up' : 'down'} signature (adjusted p)
          </p>
          <GeneChips genes={genesOf(picked)} />
        </div>
      )}
      <p className="muted small">{r.note}</p>
      <p className="muted small">{r.citation} These are hypotheses from cell-line signatures, not treatment advice.</p>
    </div>
  )
}

export function ModuleList({ r, colorOf, onPick, picked, taxid, onDone, details = true }: {
  r: ModulesResult; colorOf: (m: number) => string; onPick: (m: number | null) => void; picked: number | null; taxid: number; onDone: () => void; details?: boolean
}) {
  const m = r.modules.find((x) => x.id === picked)
  return (
    <div className="stack-sm">
      <div className="row between wrap">
        <p className="small">{plural(r.modules.length, 'module')} · modularity {r.modularity} · {r.nodes} proteins, {r.edges} interactions. Click a module to select it.</p>
        <button className="btn btn-ghost btn-sm" title="Excel workbook: modules with their proteins, then the enriched terms of every module (all and per source)" onClick={() => saveXlsx([
          { name: 'Modules', rows: r.modules.map((m) => ({ Module: m.id, Label: m.label, Proteins: m.size, Density: m.density, Genes: m.genes.join(', ') })) },
          ...sheetsByCategory(r.modules.flatMap((m) => m.terms.map((t) => ({ Module: m.id, Source: t.source, 'Term ID': t.id, Term: t.name, 'Adjusted p': t.p, 'Genes found': t.size, Genes: t.genes ?? '' }))), 'Source', 'Module terms'),
        ], 'flame_network_modules.xlsx')}>Excel</button>
      </div>
      <div className="module-grid">
        {r.modules.map((x) => (
          <button key={x.id} type="button" className={`module-card${picked === x.id ? ' on' : ''}`} style={{ borderLeftColor: colorOf(x.id) }} onClick={() => onPick(picked === x.id ? null : x.id)}>
            <strong>Module {x.id}: {x.label}</strong>
            <span className="muted small">{x.size} proteins · density {x.density}</span>
            {x.terms.slice(0, 3).map((t) => <span key={t.id} className="small">{t.source} · {t.name} <span className="muted">({formatP(t.p)})</span></span>)}
          </button>
        ))}
      </div>
      {m && m.terms.length > 0 && (
        <div className="chart-card stack-sm">
          <strong>Module {m.id}: enriched terms <span className="count">{m.terms.length}</span></strong>
          <div className="table-scroll module-terms"><table className="table compact">
            <thead><tr><th>Source</th><th>Term</th><th className="num">Adjusted p</th><th className="num">Genes</th></tr></thead>
            <tbody>{m.terms.map((t) => (
              <tr key={`${t.source}:${t.id}`}><td className="small">{t.source}</td><td>{t.name} <span className="muted small">{t.id}</span></td><td className="num">{formatP(t.p)}</td><td className="num">{t.size}</td></tr>
            ))}</tbody>
          </table></div>
        </div>
      )}
      {m && m.terms.length === 0 && <p className="muted small">Module {m.id} has no significantly enriched terms.</p>}
      {m && details && (
        <div className="chart-card stack-sm">
          <div className="row between wrap"><strong>Module {m.id}: {m.genes.length} proteins</strong><CopyButton label="Copy genes" text={m.genes.join('\n')} /></div>
          <GeneChips genes={m.genes} taxid={taxid} />
          <SaveDerived ids={m.genes} defaultName={`Module ${m.id} – ${m.label.slice(0, 40)}`} taxid={taxid} idFormat="USERINPUT" meta={{ method: 'string-module', module: m.id }} onDone={onDone} />
        </div>
      )}
      <p className="muted small">{r.method}</p>
    </div>
  )
}

/** Key of the module colours: the largest modules, named after their most significant term. */
const moduleKey = (r: ModulesResult, colorOf: (k: number) => string): NetworkLegendItem[] => [
  ...r.modules.slice(0, 8).map((m) => ({ kind: 'node' as const, color: colorOf(m.id), label: m.label.length > 44 ? `${m.label.slice(0, 43)}…` : m.label })),
  ...(r.modules.length > 8 ? [{ kind: 'node' as const, color: 'transparent', label: `and ${r.modules.length - 8} more` }] : []), { kind: 'node', color: '#a1a1aa', label: 'No module' }]

function ModulesView({ r, taxid, onDone }: { r: ModulesResult; taxid: number; onDone: () => void }) {
  const pm = usePaletteMode()
  const [picked, setPicked] = useState<number | null>(null)
  const [names, setNames] = useState(true)
  const modStyle = useNetworkStyle('modules')   // same look as before by default; the panel adds layouts, bundling…
  const net = useRef<NetworkHandle | null>(null)
  const pal = categorical(pm)
  const colorOf = (k: number) => pal[(k - 1) % pal.length]
  const graph = useMemo(() => {
    const ids = [...new Set((r.links ?? []).flatMap((e) => [e.from, e.to]))]
    return {
      nodes: ids.map((id) => {
        const k = r.membership[id]
        const inMod = r.modules.some((m) => m.id === k)
        return { id, label: id, color: inMod ? colorOf(k) : '#a1a1aa', shape: 'dot', size: picked && k === picked ? 16 : 10, title: inMod ? `${id} · module ${k}` : `${id} · small cluster` }
      }),
      // membership is null for nodes outside a kept module, so two such nodes must not share a module colour.
      edges: (r.links ?? []).map((e, i) => { const k = r.membership[e.from]; return { id: i, from: e.from, to: e.to, value: e.score, width: 0.5 + 2.5 * e.score, color: k != null && k === r.membership[e.to] ? colorOf(k) : '#d4d4d8' } }),
    }
    // eslint-disable-next-line react-hooks/exhaustive-deps
  }, [r, picked, pm])
  const sel = picked ? r.modules.find((m) => m.id === picked)?.genes ?? [] : []
  return (
    <div className="stack">
      {graph.nodes.length > 0 && (
        <div className="toolbar">
          <label>Layout <LayoutSelect style={modStyle.style} onChange={modStyle.setStyle} /></label>
          <NetworkOptions style={modStyle.style} onChange={modStyle.setStyle} onReset={modStyle.reset} handle={net} />
          <label className="check small" title="Name the modules above the network and in its image, after their most significant term"><input type="checkbox" checked={names} onChange={(e) => setNames(e.target.checked)} /> Module names</label>
        </div>
      )}
      {graph.nodes.length > 0 && <NetworkGraph nodes={graph.nodes} edges={graph.edges} height={440} selected={sel} handleRef={net} style={modStyle.style}
        exportName="flame_string_modules" legend={names ? moduleKey(r, colorOf) : undefined}
        onSelect={(ids) => { const k = r.membership[ids[0]]; setPicked(r.modules.some((m) => m.id === k) ? k : null) }} />}
      <ModuleList r={r} colorOf={colorOf} picked={picked} onPick={setPicked} taxid={taxid} onDone={onDone} />
    </div>
  )
}

/** Results saved before all terms were sent hold only the 300 most significant: say so when the list is shorter than the count. */
export const robustCapNote = (listed: number, significant: number) =>
  listed < significant ? `The list, filters and exports below include the ${listed.toLocaleString()} most significant of the ${significant.toLocaleString()} significant terms.` : null
/** The table shows the first 200 rows; say so when there are more. */
export const robustTableNote = (rows: number, max = 200) =>
  rows > max ? `Showing ${max} of ${rows.toLocaleString()} terms. Excel and CSV include them all.` : null

/** Bars of the random lists: at least 1/50 of the axis wide, so lists with no terms stay visible beside a list with hundreds. */
export const randomBins = (own: number, random: number[]) => {
  const max = Math.max(own, ...random), size = Math.max(1, Math.ceil((max * 1.1 + 1) / 50))
  return { start: -0.5, end: max + size, size }
}

function RobustnessView({ r }: { r: RobustnessResult }) {
  const [sel, setSel] = useState<string[]>([])
  const selV = usePlainSelection(sel, NO_IDS) // none while an image is exported without highlighting
  const [only, setOnly] = useState<'all' | 'stable' | 'fragile'>('all')
  const shown = r.terms.filter((t) => (only === 'all' ? true : only === 'stable' ? t.stability >= 0.8 : t.stability < 0.5))
  const rows = sel.length ? r.terms.filter((t) => sel.includes(t.id)) : shown
  const capNote = robustCapNote(r.terms.length, r.significant)
  const exp = r.terms.map((t) => ({ term_id: t.id, term: t.name, source: t.source, padj: t.padj, stability: t.stability, random_rate: t.randomRate, genes: t.genes ?? '' }))
  return (
    <div className="stack">
      <div className="stat-tiles">
        <div className="stat-tile"><strong>{r.significant}</strong><span className="small">significant terms (FDR &lt; 0.05)</span></div>
        <div className="stat-tile"><strong>{r.stable}</strong><span className="small">stable in ≥ 80% of {r.nBoot} subsamples</span></div>
        <div className="stat-tile"><strong>{r.medianRandom}</strong><span className="small">median significant terms in {r.nRandom} random lists</span></div>
        <div className="stat-tile"><strong>{r.query}</strong><span className="small">of your genes in {r.sets.toLocaleString()} gene sets</span></div>
      </div>
      <Note kind={r.significant > 0 && r.medianRandom < r.significant / 10 ? 'success' : 'warning'}>
        {r.significant === 0 ? 'No term is significant for this list with these collections.'
          : r.medianRandom < r.significant / 10 ? `Random lists of the same size give about ${r.medianRandom} significant terms, far fewer than your ${r.significant}: the enrichment is unlikely to be chance.`
          : `Random lists of the same size give about ${r.medianRandom} significant terms — not far from your ${r.significant}. Treat the enrichment with caution (very generic sets, or a list that is close to random).`}
      </Note>
      {capNote && <Note kind="info">{capNote}</Note>}
      {!!r.outsideBackground && <Note kind="info">{r.outsideBackground.toLocaleString()} of your genes {r.outsideBackground === 1 ? 'is' : 'are'} not in the background “{r.backgroundList}” and {r.outsideBackground === 1 ? 'was' : 'were'} left out.</Note>}
      <div className="two-col-tight">
        <div className="chart-card">
          <h3>Stability of each term</h3>
          <Plot colorKey="flame_stability_terms" height={360} dragmode="lasso" onSelect={(ids, add) => setSel((c) => (add ? [...new Set([...c, ...ids])] : ids))} data={[{
            type: 'scatter', mode: 'markers', x: r.terms.map((t) => t.stability), y: r.terms.map((t) => -Math.log10(Math.max(t.padj, 1e-300))),
            customdata: r.terms.map((t) => t.id), text: r.terms.map((t) => `${t.name} (${t.source})`),
            marker: { size: r.terms.map((t) => (selV.includes(t.id) ? 11 : 7)), color: r.terms.map((t) => t.randomRate), colorscale: [[0, '#16a34a'], [0.2, '#f59e0b'], [1, '#e11d48']], cmin: 0, cmax: 0.5, colorbar: { title: { text: 'random rate' } }, line: { width: r.terms.map((t) => (selV.includes(t.id) ? 1.5 : 0)), color: '#111827' } },
            hovertemplate: '%{text}<br>stability %{x:.0%} · −log10 adj. p %{y:.1f}<extra></extra>',
          } as never]} layout={{ xaxis: { title: { text: 'stability (share of subsamples)' }, range: [-0.05, 1.05], tickformat: '.0%' }, yaxis: { title: { text: '−log10 adjusted p' } },
            shapes: [{ type: 'line', x0: 0.8, x1: 0.8, yref: 'paper', y0: 0, y1: 1, line: { dash: 'dot', color: '#16a34a' } }] }} />
        </div>
        <div className="chart-card">
          <h3>Your list vs random lists</h3>
          <Plot colorKey="flame_stability_random" height={360} data={[{ type: 'histogram', x: r.randomSignificant, xbins: randomBins(r.significant, r.randomSignificant), name: 'random lists', marker: { color: '#a1a1aa' }, hovertemplate: '%{x} terms: %{y} lists<extra></extra>' } as never]}
            layout={{ xaxis: { title: { text: 'significant terms' }, range: [0, Math.max(r.significant, ...r.randomSignificant) * 1.1 + 1] }, yaxis: { title: { text: 'random lists' } }, showlegend: false,
              shapes: [{ type: 'line', x0: r.significant, x1: r.significant, yref: 'paper', y0: 0, y1: 1, line: { color: '#e11d48', width: 3 } }],
              annotations: [{ x: r.significant, yref: 'paper', y: 1, text: 'your list', showarrow: false, font: { color: '#e11d48' }, yanchor: 'bottom' }] }} />
          <table className="table compact"><thead><tr><th>FDR threshold</th>{r.thresholds.map((t) => <th key={t.fdr}>{t.fdr}</th>)}</tr></thead>
            <tbody><tr><td>Significant terms</td>{r.thresholds.map((t) => <td key={t.fdr}>{t.terms}</td>)}</tr></tbody></table>
        </div>
      </div>
      <div className="toolbar">
        <label>Show <select className="input input-sm" value={only} onChange={(e) => setOnly(e.target.value as typeof only)}><option value="all">all significant terms</option><option value="stable">stable (≥ 80%)</option><option value="fragile">fragile (&lt; 50%)</option></select></label>
        {sel.length > 0 && <><span className="small">{sel.length} selected</span><button className="btn btn-ghost btn-sm" onClick={() => setSel([])}>Clear</button></>}
        <span className="toolbar-spacer" />
        <CopyButton label="Copy names" text={rows.map((t) => t.name).join('\n')} />
        <button className="btn btn-ghost btn-sm" title={`Excel workbook: ${capNote ? 'the listed' : 'all'} terms, one sheet per source, and the FDR thresholds`} onClick={() => saveXlsx([
          ...sheetsByCategory(r.terms.map((t) => ({ Source: t.source, 'Term ID': t.id, Term: t.name, 'Adjusted p': t.padj, Stability: t.stability, 'Random rate': t.randomRate, Genes: t.genes ?? '' })), 'Source', 'Terms'),
          { name: 'FDR thresholds', rows: r.thresholds.map((t) => ({ 'FDR threshold': t.fdr, 'Significant terms': t.terms })) },
        ], 'flame_robustness.xlsx')}>Excel</button>
        <button className="btn btn-ghost btn-sm" onClick={() => saveText(toCsv(exp, Object.keys(exp[0] ?? {}).map((k) => ({ key: k, label: k }))), 'flame_robustness.csv', 'text/csv')}>CSV</button>
      </div>
      <div className="table-scroll"><table className="table compact">
        <thead><tr><th>Term</th><th>Source</th><th>Adjusted p</th><th>Stability</th><th>Random rate</th><th>Genes</th></tr></thead>
        <tbody>{rows.slice(0, 200).map((t) => (
          <tr key={t.id}><td>{t.name}</td><td>{t.source}</td><td>{formatP(t.padj)}</td>
            <td><span className="meter"><i style={{ width: `${t.stability * 100}%`, background: t.stability >= 0.8 ? '#16a34a' : t.stability >= 0.5 ? '#f59e0b' : '#e11d48' }} /></span> {Math.round(t.stability * 100)}%</td>
            <td>{Math.round(t.randomRate * 100)}%</td>
            <td className="genes-cell"><GeneList genes={t.genes ?? ''} /></td></tr>
        ))}</tbody>
      </table></div>
      {robustTableNote(rows.length) && <p className="muted small">{robustTableNote(rows.length)}</p>}
      <p className="muted small">{r.method}</p>
    </div>
  )
}
