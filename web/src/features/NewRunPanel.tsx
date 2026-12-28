import { TableTextArea } from '../components/TableTextArea'
import { useQuery } from '@tanstack/react-query'
import { useEffect, useMemo, useRef, useState } from 'react'
import { API_BASE, api } from '../api/client'
import { useConfig, useInvalidateWorkspace, useStartRuns } from '../api/hooks'
import type { AnalyteList, CustomSource, ToolConfig } from '../api/types'
import { BusyBar, ErrorNote, Field, Modal, Note, Segmented } from '../components/ui'
import { ToolLogo } from '../components/ToolLogo'
import { SplitUpDown, offersAny } from './UpDownRunPanel'
import { genomeWarning, linkedBackground, MEASURED } from './background'

const METRIC_HELP: Record<string, string> = {
  gSCS: 'g:SCS — g:Profiler’s own correction, accounts for the GO structure',
  fdr: 'FDR — Benjamini–Hochberg false discovery rate',
  bonferroni: 'Bonferroni — most conservative',
  BH: 'FDR (Benjamini–Hochberg)',
  BY: 'FDR (Benjamini–Yekutieli)',
  holm: 'Holm', hochberg: 'Hochberg', hommel: 'Hommel',
  top: 'Top 100 terms (no threshold)',
  FDR: 'FDR', NONE: 'Uncorrected p-value', BONFERRONI: 'Bonferroni',
  p_value: 'Uncorrected p-value',
  adjusted_pvalue: 'Adjusted p-value (Benjamini–Hochberg)',
  none: 'Uncorrected p-value',
}

/** backgroundListId: a list id; GENOME = this tool uses the whole genome; unset = the background chosen for all tools. */
interface ToolSettings { correction?: string; threshold?: number; backgroundListId?: string }
export const GENOME = 'genome'

/** An uploaded background (statistical universe), kept apart from the lists to analyse. */
export const isBackgroundList = (l: AnalyteList) => l.meta?.role === 'background'

/** Per-tool settings sent for one list: a background of another organism, or one of the analysed lists, is left out.
 *  `keys` are the tools to send settings for, `background` the list chosen for all tools (a tool's own choice wins). */
export function perToolFor(perTool: Record<string, ToolSettings>, l: AnalyteList, lists: AnalyteList[], listIds: string[], threshold: number,
  keys: string[] = [], background?: string) {
  return Object.fromEntries([...new Set([...Object.keys(perTool), ...keys])].map((k) => {
    const v = perTool[k] ?? {}
    const want = v.backgroundListId === GENOME ? undefined : v.backgroundListId ?? (background === MEASURED ? linkedBackground(l, lists)?.id : background)
    const bg = lists.find((x) => x.id === want)
    // The list's own measured genes stay its background even when they (a ranked list) are analysed too.
    const ok = !!bg && bg.organismTaxId === l.organismTaxId && (!listIds.includes(bg.id) || (want === linkedBackground(l, lists)?.id))
    return [k, { ...v, threshold: v.threshold ?? threshold, backgroundListId: ok ? bg.id : undefined }]
  }))
}

/** Split IDs pasted or read from a file, as the server does for lists. With `firstColumn`, only the first cell of each line
 *  (a table with counts or p-values beside the IDs); with `skipFirstRow`, the header line is left out. */
export function parseBackgroundIds(text: string, firstColumn: boolean, skipFirstRow: boolean) {
  let lines = text.split(/\r\n|\n|\r/)
  if (skipFirstRow) lines = lines.slice(1)
  const cells = firstColumn ? lines.map((x) => x.trim().split(/[\t,;]+|\s+/)[0] ?? '') : lines.flatMap((x) => x.split(/[\t,;\s]+/))
  const seen = new Set<string>()
  const ids: string[] = []
  for (const c of cells) {
    const id = c.trim().replace(/^["']|["']$/g, '')
    if (!id || !/^[A-Za-z0-9_.:-]+$/.test(id) || seen.has(id.toLowerCase())) continue
    seen.add(id.toLowerCase()); ids.push(id)
  }
  return ids
}

// Column names of gene tables, in lower case without punctuation.
const HEADER_CELL = /^(genes?|genes?(id|name|symbol)s?|symbols?|ids?|names?|identifiers?|(ensembl|entrez|ncbi|uniprot|refseq|hgnc)(gene)?(id|name|symbol)?s?|proteins?|proteinids?|accessions?|probes?|probe(set)?ids?|transcripts?(id)?|description|chr|chrom(osome)?|start|end|strand|length|(gene)?(bio)?type|basemean|avg?expr|log2?(fc|foldchange|cpm|tpm)|foldchange|fc|lfcse|stat|t|b|p|pval(ue)?|padj|adjpval(ue)?|fdr|qval(ue)?|counts?|scores?|tpm|fpkm|rpkm|cpm)$/
const cellsOf = (line: string) => line.split(/[\t,;]/).map((c) => c.trim().replace(/^["']|["']$/g, '').trim())
const mostly = (n: number, of: number) => of > 0 && n > of / 2

/**
 * How a pasted or uploaded background is laid out. Several cells per line are either a table (IDs in the first column,
 * then counts, p-values, a description, a chromosome…) or simply several IDs per line ("TP53, BRCA1, EGFR"), where every
 * cell counts. `several`: most lines hold more than one cell; `table`: only the first column holds IDs; `header`: the
 * first line names the columns.
 */
export function backgroundLayout(text: string): { several: boolean; table: boolean; header: boolean } {
  const rows = text.split(/\r\n|\n|\r/).filter((x) => x.trim()).slice(0, 50).map(cellsOf)
  const several = rows.length > 1 && mostly(rows.filter((r) => r.filter(Boolean).length > 1).length, rows.length)
  if (!several) return { several, table: false, header: false }
  const isNumber = (c: string) => c !== '' && Number.isFinite(Number(c))
  const names = rows[0].filter((c) => HEADER_CELL.test(c.toLowerCase().replace(/[^a-z0-9]/g, ''))).length
  const body = rows.slice(1)
  const width = Math.max(...rows.map((r) => r.length))
  const columns = Array.from({ length: width - 1 }, (_, i) => body.map((r) => r[i + 1] ?? '').filter(Boolean))
  const numeric = columns.map((c) => mostly(c.filter((v) => isNumber(v) || /^(na|nan|-?inf)$/i.test(v)).length, c.length))
  // Whole numbers in every column, the first one too, are NCBI Gene IDs unless a header says otherwise.
  const geneNumbers = rows.flat().filter(Boolean).every((c) => /^\d+$/.test(c))
  // A first line of names over columns of numbers (sample names over counts), or R's empty first header cell.
  const overNumbers = numeric.some((n, i) => n && !!rows[0][i + 1] && !isNumber(rows[0][i + 1]))
  const header = !geneNumbers && (names > 0 && (names > 1 || numeric.some(Boolean) || names >= rows[0].filter(Boolean).length / 2)
    || overNumbers || (rows[0][0] === '' && rows[0].length > 1 && body.every((r) => r[0] !== '')))
  // Columns that cannot be IDs: numbers, free text, or a few values repeated (a chromosome, a biotype).
  const notIds = columns.some((c, i) => numeric[i] || mostly(c.filter((v) => !/^[A-Za-z0-9_.:-]+$/.test(v)).length, c.length)
    || (c.length >= 6 && new Set(c.map((v) => v.toLowerCase())).size <= c.length / 3))
  return { several, table: header || (notIds && !geneNumbers), header }
}

/** Clears a chosen background that is no longer offered (the picked lists changed). Same object when nothing changes. */
export function dropHiddenBackgrounds(perTool: Record<string, ToolSettings>, optionIds: string[]) {
  const stale = Object.entries(perTool).filter(([, v]) => v.backgroundListId && v.backgroundListId !== GENOME && !optionIds.includes(v.backgroundListId))
  if (!stale.length) return perTool
  return { ...perTool, ...Object.fromEntries(stale.map(([k, v]) => [k, { ...v, backgroundListId: undefined }])) }
}

/** The sources to start from: set once, when the config first arrives. Later an empty choice (Clear) stays empty. */
export const startingSources = (seeded: boolean, chosen: string[], defaults: string[]) => (seeded || chosen.length ? null : defaults)

/** Deletes an uploaded gene-set collection once the user confirms: it cannot be brought back. */
export function deleteOwnSet(s: { id: string; name: string }, onDeleted: () => void, ask: (q: string) => boolean = (q) => confirm(q)) {
  if (!ask(`Delete "${s.name}" from this workspace? You will need to upload it again.`)) return false
  api(`/sources/${s.id}`, { method: 'DELETE' }).then(onDeleted)
  return true
}

export function NewRunPanel({ lists, sources, initialListId, initialListIds, onClose, preset, onUpDown }: { lists: AnalyteList[]; sources: CustomSource[]; initialListId?: string; /** Several lists ticked in the lists panel: the same analysis is started on each. */ initialListIds?: string[]; onClose: () => void; preset?: 'celltypes' | 'literature'; /** Open the up/down GO step for a volcano pair. */ onUpDown?: (pairId: string) => void }) {
  const { data: config } = useConfig()
  const cellTypeSources = config?.datasourceCategories.find((c) => c.category === 'Cell types')?.sources.map((s) => s.id) ?? []
  const literatureSources = config?.datasourceCategories.find((c) => c.category === 'Literature')?.sources.map((s) => s.id) ?? []
  const start = useStartRuns()
  const invalidateWs = useInvalidateWorkspace()
  const [loadingExample, setLoadingExample] = useState(false)
  // Up/down lists saved together (from a volcano table, or split from a ranked list) are analysed together: ticking one ticks its partner.
  const withPartners = (ids: string[]) => {
    const pairs = new Set(lists.filter((l) => ids.includes(l.id) && l.meta?.direction && l.meta?.pairId).map((l) => String(l.meta.pairId)))
    return [...new Set([...ids, ...lists.filter((l) => l.meta?.direction && pairs.has(String(l.meta.pairId))).map((l) => l.id)])]
  }
  const startIds = withPartners((initialListIds?.length ? initialListIds : initialListId ? [initialListId] : []).filter((id) => lists.some((l) => l.id === id)))
  const initial = lists.find((l) => l.id === startIds[0])
  const [paradigm, setParadigm] = useState<'ORA' | 'GSEA'>(initial?.ranked ? 'GSEA' : 'ORA')
  // Uploaded backgrounds are offered under Background, not as lists to analyse (unless the panel was opened on one).
  const analysable = lists.filter((l) => !isBackgroundList(l) || startIds.includes(l.id))
  const usableLists = paradigm === 'GSEA' ? analysable.filter((l) => l.ranked) : analysable
  // One or more lists; the same tools and settings run on each of them.
  const [listIds, setListIds] = useState<string[]>(startIds.length ? startIds : analysable[0] ? [analysable[0].id] : [])
  const picked = usableLists.filter((l) => listIds.includes(l.id))
  const list = picked[0]   // drives organism-specific options (tool support, background lists)
  const mixedOrganisms = new Set(picked.map((l) => l.organismTaxId)).size > 1
  const [progress, setProgress] = useState<string | null>(null)
  const [showGmt, setShowGmt] = useState(false)
  const [showSplit, setShowSplit] = useState(false)
  const [showSignature, setShowSignature] = useState(false)
  const [tools, setTools] = useState<string[]>(preset === 'celltypes' ? ['enrichr', 'clusterprofiler'] : preset === 'literature' ? ['string', 'enrichr'] : initial?.ranked ? ['clusterprofiler'] : ['gprofiler'])
  const shownParadigm = useRef(paradigm)
  const toolOffers = (key: string) => (config?.tools.find((t) => t.key === key)?.paradigms ?? ['ORA']).includes(paradigm)
  useEffect(() => {
    setTools((ts) => {
      const kept = ts.filter(toolOffers)
      return kept.length ? kept : paradigm === 'GSEA' ? ['clusterprofiler'] : ['gprofiler']
    })
    // GSEA picks from MSigDB; switching paradigm starts from that paradigm's usual gene sets.
    if (config && shownParadigm.current !== paradigm) setDatasources(paradigm === 'GSEA' ? config.gseaDefaultDatasources : config.defaultDatasources)
    if (config) shownParadigm.current = paradigm
    // eslint-disable-next-line react-hooks/exhaustive-deps
  }, [paradigm, config])
  const [customIds, setCustomIds] = useState<string[]>([])
  const [datasources, setDatasources] = useState<string[]>([])
  const [threshold, setThreshold] = useState(0.05)
  const [perTool, setPerTool] = useState<Record<string, ToolSettings>>({})
  // The background for every tool that takes one: a list id, MEASURED (each list's own measured genes) or '' (whole genome).
  // null: not chosen by the user, so MEASURED when Flame knows the measured genes of a picked list.
  const [chosenBackground, setBackground] = useState<string | null>(null)
  const [showBgUpload, setShowBgUpload] = useState(false)
  const [showAdvanced, setShowAdvanced] = useState(false)
  const [result, setResult] = useState<{ created: string[]; reused: string[]; skipped: { tool: string; reason: string }[] } | null>(null)

  const seeded = useRef(false)
  useEffect(() => {
    if (!config) return
    const first = startingSources(seeded.current, datasources, preset === 'celltypes' ? cellTypeSources : preset === 'literature' ? literatureSources : paradigm === 'GSEA' ? config.gseaDefaultDatasources : config.defaultDatasources)
    seeded.current = true
    if (first) setDatasources(first)
    // eslint-disable-next-line react-hooks/exhaustive-deps
  }, [config])

  const support = useQuery({
    queryKey: ['tool-support', list?.organismTaxId],
    queryFn: () => api<{ tools: { key: string; supported: boolean }[] }>(`/organisms/${list!.organismTaxId}/tools`, { workspace: null }),
    enabled: !!list,
  })
  const supported = (key: string) => support.data?.tools.find((t) => t.key === key)?.supported ?? true
  // Tools with a list-size limit (PANTHER): unavailable when every chosen list is longer; with several
  // lists, the server leaves them out only for the long ones (and says so).
  const tooLong = (t: ToolConfig) => !!t.maxIds && picked.length > 0 && picked.every((l) => l.size > t.maxIds!)
  const longKeys = (config?.tools ?? []).filter(tooLong).map((t) => t.key).join(',')
  useEffect(() => {
    if (longKeys) setTools((ts) => ts.filter((k) => !longKeys.split(',').includes(k)))
  }, [longKeys])
  useEffect(() => {
    // Drop tools that do not support the list's organism.
    if (support.data) setTools((ts) => ts.filter((t) => supported(t)))
    // eslint-disable-next-line react-hooks/exhaustive-deps
  }, [support.data])

  const toolCfg = (key: string) => config?.tools.find((t) => t.key === key)
  const supportedSources = useMemo(() => new Set(tools.flatMap((k) => toolCfg(k)?.datasources ?? [])),
    // eslint-disable-next-line react-hooks/exhaustive-deps
    [tools, config])
  const chosenSources = datasources.filter((d) => supportedSources.has(d))
  const backgroundOptions = lists.filter((l) => !listIds.includes(l.id) && l.organismTaxId === list?.organismTaxId)
  const bgOptionIds = backgroundOptions.map((l) => l.id).join(',')
  useEffect(() => {
    setPerTool((p) => dropHiddenBackgrounds(p, bgOptionIds.split(',')))
    setBackground((b) => (b && b !== MEASURED && !bgOptionIds.split(',').includes(b) ? null : b))
  }, [bgOptionIds])
  const linked = picked.map((l) => linkedBackground(l, lists))
  const hasLinked = linked.some(Boolean)
  const background = chosenBackground === MEASURED && !hasLinked ? '' : chosenBackground ?? (hasLinked ? MEASURED : '')
  const linkedNames = [...new Map(linked.filter((l): l is AnalyteList => !!l).map((l) => [l.id, l])).values()]
  const bgList = background === MEASURED ? linkedNames[0] : backgroundOptions.find((l) => l.id === background)
  // Picked lists that would be tested against the whole genome although they may come from an experiment.
  const onGenome = picked.filter((_, i) => (background === MEASURED ? !linked[i] : !background))
  const warnings = onGenome.map((l) => ({ l, why: genomeWarning(l) })).filter((x) => x.why !== null)
  // With a background chosen, tools that cannot use one (Enrichr, Reactome) cannot be picked: they would ignore it.
  const bgActive = paradigm === 'ORA' && !!bgList
  const noBgTools = (config?.tools ?? []).filter((t) => toolOffers(t.key) && !t.supportsBackground)
  const bgBlocked = (key: string) => bgActive && !toolCfg(key)?.supportsBackground
  useEffect(() => {
    if (bgActive) setTools((ts) => (ts.some(bgBlocked) ? ts.filter((k) => !bgBlocked(k)) : ts))
    // eslint-disable-next-line react-hooks/exhaustive-deps
  }, [bgActive, tools.join(',')])
  // Lists of the workspace that cannot be the background, with the reason (shown greyed out in the menu).
  const bgUnavailable = (l: AnalyteList) => listIds.includes(l.id) ? 'being analysed' : l.organismTaxId !== list?.organismTaxId ? 'another organism' : null
  // A ticked tool that offers none of the chosen sources is not run (it would otherwise run on other sources).
  const idleTools = chosenSources.length ? tools.filter((k) => !offersAny(toolCfg(k), chosenSources)) : []
  const runTools = tools.filter((k) => !idleTools.includes(k))
  const canSubmit = !!list && (runTools.length > 0 || customIds.length > 0) && (customIds.length > 0 || chosenSources.length > 0)
    && (paradigm === 'ORA' || picked.every((l) => l.ranked))

  const submit = async () => {
    if (!picked.length) return
    let failed = false
    const total = { created: [] as string[], reused: [] as string[], skipped: [] as { tool: string; reason: string }[] }
    try {
      for (const [i, l] of picked.entries()) {
        if (picked.length > 1) setProgress(`Starting runs for ${l.name} (${i + 1} of ${picked.length})`)
        const r = await start.mutateAsync({
          listId: l.id, paradigm, tools: runTools, sourceIds: customIds, datasources: chosenSources, threshold,
          perTool: perToolFor(perTool, l, lists, listIds, threshold, paradigm === 'ORA' ? [...runTools, ...(customIds.length ? ['custom'] : [])] : [], paradigm === 'ORA' ? background : undefined),
        })
        total.created.push(...r.created); total.reused.push(...r.reused)
        total.skipped.push(...r.skipped.map((x) => ({ tool: picked.length > 1 ? `${l.name} · ${x.tool}` : x.tool, reason: x.reason })))
      }
    } catch { failed = true /* shown through start.error; runs already started are kept */ }
    setProgress(null)
    if (total.created.length || total.reused.length || total.skipped.length) setResult(total)
    if (!failed && !total.skipped.length && (total.created.length || total.reused.length)) setTimeout(onClose, 900)
  }

  const setTool = (key: string, patch: ToolSettings) => setPerTool((p) => ({ ...p, [key]: { ...p[key], ...patch } }))

  return (
    <Modal title="New enrichment run" size="xl" onClose={onClose} palette={false}
      subtitle="Each selected tool runs separately; you can compare them afterwards."
      footer={<>
        <span className="muted small">{picked.length > 1 ? `${picked.length} lists × ` : ''}{runTools.length + customIds.length} run{runTools.length + customIds.length === 1 ? '' : 's'}{picked.length > 1 ? ` = ${picked.length * (runTools.length + customIds.length)} runs` : ''} · {chosenSources.length} sources</span>
        <button className="btn btn-ghost" onClick={onClose}>Cancel</button>
        <button className="btn btn-primary" disabled={!canSubmit || start.isPending} onClick={submit}>{start.isPending ? 'Starting…' : picked.length > 1 ? `Run enrichment on ${picked.length} lists` : 'Run enrichment'}</button>
      </>}>
      <div className="run-form">
        <section>
          <h3>1 · What to analyse</h3>
          <Field label="Analysis type" hint={paradigm === 'ORA'
            ? 'Over-representation: are some functions more common in your list than expected by chance?'
            : 'Gene set enrichment (GSEA): do the genes of a function sit at the top or bottom of your ranked list? Needs a list with scores.'}>
            <Segmented label="Analysis type" value={paradigm} onChange={setParadigm}
              options={[{ value: 'ORA', label: 'Over-representation (ORA)' }, { value: 'GSEA', label: 'Ranked list (GSEA)' }]} />
          </Field>
          {paradigm === 'GSEA' && !usableLists.length ? (
            <div className="stack-sm">
              <Note kind="warning">You have no ranked lists yet. Create one from a volcano table (“Save whole table as ranked list”) or paste IDs with scores (“IDs with scores” in Paste or upload).</Note>
              <button type="button" className="btn btn-secondary" disabled={loadingExample} onClick={async () => {
                setLoadingExample(true)
                try {
                  const ex = await api<{ text: string }>('/inputs/examples/ranked')
                  const l = await api<{ id: string }>('/lists', { body: { name: 'Example ranked genes (DE)', text: ex.text, ranked: true, skipFirstRow: true, organismTaxId: 9606, uniqueName: true, meta: { source: 'example', method: 'volcano-ranked' } } })
                  await invalidateWs()
                  setListIds([l.id])
                } finally { setLoadingExample(false) }
              }}>{loadingExample ? 'Loading…' : 'Load an example ranked list (all 12,426 genes of a differential-expression experiment)'}</button>
            </div>
          ) : (
            <Field label={picked.length > 1 ? `Lists (${picked.length} selected — the same analysis runs on each)` : 'Lists (tick several to run the same analysis on each)'}>
              <div className="run-lists">
                {usableLists.map((l) => (
                  <label key={l.id} className="check">
                    <input type="checkbox" checked={listIds.includes(l.id)} onChange={() => setListIds((cur) => (cur.includes(l.id) ? cur.filter((x) => x !== l.id) : withPartners([...cur, l.id])))} />
                    <span>{l.name} {l.meta?.direction === 'up' ? <span className="dir-badge dir-up" title="Up-regulated genes (paired with a down list)">▲ up</span> : l.meta?.direction === 'down' ? <span className="dir-badge dir-down" title="Down-regulated genes (paired with an up list)">▼ down</span> : null} <span className="muted small">— {l.size} IDs{l.ranked ? ', ranked' : ''}, {l.organismName.replace(/ \[NCBI.*$/, '')}</span></span>
                  </label>
                ))}
              </div>
              {usableLists.length > 1 && (
                <span className="row">
                  <button type="button" className="btn btn-ghost btn-sm" onClick={() => setListIds(usableLists.map((l) => l.id))}>Select all</button>
                  <button type="button" className="btn btn-ghost btn-sm" onClick={() => setListIds([])}>None</button>
                </span>
              )}
              {picked.length === 0 && <span className="muted small">Tick at least one list.</span>}
              {(() => {
                const half = picked.find((l) => l.meta?.direction && l.meta?.pairId)
                const pairId = half?.meta.pairId
                return pairId && onUpDown && paradigm === 'ORA' ? (
                  <Note kind="info">These are the <strong>up- and down-regulated</strong> genes {half?.meta.method === 'ranked-split' ? 'of one list with scores' : 'of one volcano plot'}.{' '}
                    <button type="button" className="btn btn-secondary btn-sm" onClick={() => onUpDown(String(pairId))}>Open the up &amp; down GO enrichment step →</button>
                    {' '}runs your chosen tools on both and opens their results together.</Note>
                ) : null
              })()}
              {picked.length === 1 && picked[0].ranked && !picked[0].meta?.direction && onUpDown && (
                <div className="note note-info">
                  <div className="row between wrap">
                    <span><strong>Up &amp; down:</strong> this list has scores. Enrich its up-regulated (positive score) and down-regulated (negative score) genes separately and see both in one figure.</span>
                    {!showSplit && <button type="button" className="btn btn-secondary btn-sm" onClick={() => setShowSplit(true)}>Up &amp; down enrichment…</button>}
                  </div>
                  {showSplit && <SplitUpDown key={picked[0].id} list={picked[0]} lists={lists} onPair={onUpDown} />}
                </div>
              )}
              {mixedOrganisms && <Note kind="warning">The selected lists are from different organisms. Tool availability below is shown for {list?.organismName.replace(/ \[NCBI.*$/, '')}; a tool that does not support another list's organism is skipped for that list and reported.</Note>}
            </Field>
          )}
          {paradigm === 'ORA' && list && (
            <div className="field">
              <span className="field-label">Background <span className="muted small">(Optional but recommended)</span></span>
              <div className="row wrap">
                <select className="input" aria-label="Background for all tools" value={background} onChange={(e) => setBackground(e.target.value)}>
                  {hasLinked && <option value={MEASURED}>Measured genes of {linkedNames.length === 1 ? `the experiment: ${linkedNames[0].name.replace(/^Measured genes: /, '')} (${linkedNames[0].size.toLocaleString()} genes)` : `each list's own experiment`} · recommended</option>}
                  <option value="">Whole genome (each tool's default)</option>
                  {backgroundOptions.length > 0 && <optgroup label="Your lists">
                    {backgroundOptions.map((l) => <option key={l.id} value={l.id}>{l.name} ({l.size.toLocaleString()} IDs){isBackgroundList(l) ? ' · background' : ''}</option>)}
                  </optgroup>}
                  {lists.some(bgUnavailable) && <optgroup label="Not usable here">
                    {lists.filter(bgUnavailable).map((l) => <option key={l.id} value={l.id} disabled>{l.name} ({l.size.toLocaleString()} IDs) · {bgUnavailable(l)}</option>)}
                  </optgroup>}
                </select>
                <button type="button" className="btn btn-secondary btn-sm" onClick={() => setShowBgUpload(true)}
                  title="Paste or upload the genes your experiment measured, to use as the background">Upload a background list…</button>
              </div>
              <span className="field-hint">{background === MEASURED
                ? `Your list was picked from a table of measured genes, so it is compared with those genes. Against the whole genome, genes that are merely active in your sample would look enriched.${picked.length > linked.filter(Boolean).length ? ' Lists without known measured genes use the whole genome.' : ''}`
                : bgList
                ? `Every chosen tool that accepts a background compares your list with these ${bgList.size.toLocaleString()} IDs instead of the whole genome.${mixedOrganisms ? ' Lists of another organism use the whole genome.' : ''}`
                : 'By default, each tool compares your list with all annotated genes of the organism. Upload the genes your experiment could detect (e.g. all genes expressed or measured) for a fairer test.'}</span>
              {warnings.length > 0 && <Note kind="warning"><strong>{warnings.length === 1 && picked.length === 1 ? 'This list' : warnings.map((x) => x.l.name).join(', ')} will be compared with the whole genome.</strong> If it comes from an experiment, upload or choose the genes the experiment measured: otherwise genes that are merely active in the sample look enriched, and all tools can report the same false terms.{warnings.some((x) => x.why) ? ` ${warnings.find((x) => x.why)!.why}` : ''}</Note>}
              {bgActive && noBgTools.length > 0 && <Note kind="info">{noBgTools.map((t) => t.name).join(' and ')} cannot use your own background, so {noBgTools.length === 1 ? 'it is' : 'they are'} not available below. Choose <em>Whole genome</em> to use {noBgTools.length === 1 ? 'it' : 'them'}.</Note>}
            </div>
          )}
        </section>

        <section>
          <div className="row between">
            <h3>2 · Which tools</h3>
            <span className="row">
              <button className="btn btn-ghost btn-sm" title="Select every tool that offers this analysis type and supports the list's organism"
                onClick={() => setTools((config?.tools ?? []).filter((t) => toolOffers(t.key) && supported(t.key) && !tooLong(t) && !bgBlocked(t.key)).map((t) => t.key))}>Select all</button>
              <button className="btn btn-ghost btn-sm" onClick={() => setTools([])}>Clear</button>
            </span>
          </div>
          <div className="chip-grid">
            {(config?.tools ?? []).map((t) => {
              if (!toolOffers(t.key)) return null
              const long = tooLong(t)
              const noBg = bgBlocked(t.key)
              const ok = supported(t.key) && !long && !noBg
              const on = tools.includes(t.key)
              return (
                <button key={t.key} type="button" className={`tool-chip${on ? ' on' : ''}`} disabled={!ok} aria-pressed={on}
                  title={noBg ? `${t.name} always uses its own background; choose "Whole genome" under Background to use it` : long ? `${t.name} takes lists of up to ${t.maxIds!.toLocaleString()} IDs` : ok ? `${t.name}: ${t.organismCount.toLocaleString()} organisms` : `${t.name} does not support this organism`}
                  style={{ ['--chip-color' as string]: t.color }}
                  onClick={() => setTools((s) => (on ? s.filter((x) => x !== t.key) : [...s, t.key]))}>
                  <ToolLogo tool={t.key} size={18} />{t.name}{noBg ? <span className="small"> (no custom background)</span> : long ? <span className="small"> (lists up to {t.maxIds!.toLocaleString()} IDs)</span> : !ok && <span className="small"> (not for this organism)</span>}
                </button>
              )
            })}
          </div>
          {(
            <div className="own-sets">
              <div className="row between wrap">
                <span className="field-label">{paradigm === 'GSEA' ? 'Your own signatures' : 'Your own pathway sets'} <span className="muted small">optional</span></span>
                <span className="row">
                  <button type="button" className="btn btn-ghost btn-sm" onClick={() => setShowSignature(true)} title="Paste the genes of one signature (e.g. from a paper or your own experiment)">+ Paste a signature</button>
                  <button type="button" className="btn btn-ghost btn-sm" onClick={() => setShowGmt(true)} title="Upload a collection of gene sets as a GMT file">+ Upload GMT</button>
                </span>
              </div>
              {sources.length === 0
                ? <p className="muted small">{paradigm === 'GSEA'
                  ? 'Test your ranking against your own signature: paste its genes (from a paper, another experiment or a cell type) or upload several as a GMT file. Flame runs GSEA on them as a separate run, always reports them (significant or not) and draws their enrichment plot.'
                  : 'Besides the tools above, you can test your list against your own gene sets (pathways or signatures): paste one signature or upload a collection as a GMT file. Flame tests them itself, as a separate run.'}</p>
                : (
                  <div className="chip-grid">
                    {sources.map((s) => {
                      const on = customIds.includes(s.id)
                      return (
                        <span key={s.id} className="own-set">
                          <button type="button" className={`tool-chip${on ? ' on' : ''}`} aria-pressed={on}
                            onClick={() => setCustomIds((c) => (on ? c.filter((x) => x !== s.id) : [...c, s.id]))}>
                            <i aria-hidden="true" />{s.name} <span className="muted small">{s.termCount ?? s.term_count} sets</span>
                          </button>
                          <button type="button" className="icon-btn" aria-label={`Delete ${s.name}`} title={`Delete the collection "${s.name}" from this workspace`}
                            onClick={() => { if (deleteOwnSet(s, invalidateWs)) setCustomIds((c) => c.filter((x) => x !== s.id)) }}>×</button>
                        </span>
                      )
                    })}
                  </div>
                )}
            </div>
          )}
        </section>

        <section>
          <div className="row between">
            <h3>3 · Where to look</h3>
            <span className="row">
              <button className="btn btn-ghost btn-sm" onClick={() => setDatasources([...supportedSources])}>Select all</button>
              <button className="btn btn-ghost btn-sm" onClick={() => setDatasources((paradigm === 'GSEA' ? config?.gseaDefaultDatasources : config?.defaultDatasources) ?? [])}>Defaults</button>
              {cellTypeSources.length > 0 && <button className="btn btn-ghost btn-sm" title="PanglaoDB, CellMarker, Azimuth, Tabula Sapiens and MSigDB C8 marker sets (Enrichr and clusterProfiler)"
                onClick={() => { setParadigm('ORA'); setTools((t) => [...new Set([...t.filter((k) => offersAny(toolCfg(k), cellTypeSources)), 'enrichr', 'clusterprofiler'])].filter((k) => !bgBlocked(k))); setDatasources(cellTypeSources) }}>Cell types</button>}
              {literatureSources.length > 0 && <button className="btn btn-ghost btn-sm" title="PubMed (STRING), GeneSigDB and Rummagene (Enrichr): published gene sets"
                onClick={() => { setParadigm('ORA'); setTools((t) => [...new Set([...t.filter((k) => offersAny(toolCfg(k), literatureSources)), 'string', 'enrichr'])].filter((k) => !bgBlocked(k))); setDatasources(literatureSources) }}>Literature</button>}
              <button className="btn btn-ghost btn-sm" onClick={() => setDatasources([])}>Clear</button>
            </span>
          </div>
          {paradigm === 'GSEA' ? (
            <div className="source-groups">
              <p className="muted small">Gene sets from the Molecular Signatures Database (MSigDB), grouped by its collections. Hallmark is the usual first choice; large collections (CGP, GO, ImmuneSigDB) take longer and need stronger evidence after multiple-testing correction.</p>
              {(config?.msigdbCollections ?? []).map((cl) => {
                const n = cl.sources.filter((s) => chosenSources.includes(s.id)).length
                return (
                  <details key={cl.code} open={n > 0 || cl.code === 'H'}>
                    <summary><strong>{cl.code}</strong> {cl.name} <span className="muted small">({n}/{cl.sources.length}) · {cl.text}</span></summary>
                    <div className="source-list">
                      {cl.sources.map((s) => (
                        <label key={s.id} className={`check${supportedSources.has(s.id) ? '' : ' muted'}`}>
                          <input type="checkbox" disabled={!supportedSources.has(s.id)} checked={chosenSources.includes(s.id)}
                            onChange={() => setDatasources((d) => (d.includes(s.id) ? d.filter((x) => x !== s.id) : [...d, s.id]))} />
                          {s.label}{s.sets != null && <span className="muted small"> · {s.sets.toLocaleString()} sets</span>}
                        </label>
                      ))}
                    </div>
                  </details>
                )
              })}
            </div>
          ) : (
          <div className="source-groups">
            {(config?.datasourceCategories ?? []).map((cat) => {
              const avail = cat.sources.filter((s) => supportedSources.has(s.id))
              return (
                <details key={cat.category} open={cat.sources.some((s) => chosenSources.includes(s.id)) || cat.category.startsWith('Gene Ontology')}>
                  <summary>{cat.category} <span className="muted small">({cat.sources.filter((s) => chosenSources.includes(s.id)).length}/{avail.length})</span></summary>
                  <div className="source-list">
                    {cat.sources.map((s) => {
                      const usable = supportedSources.has(s.id)
                      const by = tools.filter((k) => toolCfg(k)?.datasources.includes(s.id))
                      return (
                        <label key={s.id} className={`check${usable ? '' : ' muted'}`} title={usable ? `Supported by ${by.map((k) => toolCfg(k)?.name).join(', ')}` : 'None of the selected tools offer this source'}>
                          <input type="checkbox" disabled={!usable} checked={chosenSources.includes(s.id)}
                            onChange={() => setDatasources((d) => (d.includes(s.id) ? d.filter((x) => x !== s.id) : [...d, s.id]))} />
                          {s.label}
                          <span className="dots" aria-hidden="true">{by.map((k) => <i key={k} style={{ background: toolCfg(k)?.color }} />)}</span>
                        </label>
                      )
                    })}
                  </div>
                </details>
              )
            })}
          </div>
          )}
          {idleTools.length > 0 && <Note kind="warning">{idleTools.map((k) => toolCfg(k)?.name ?? k).join(', ')} {idleTools.length === 1 ? 'offers' : 'offer'} none of the chosen sources and will not run.</Note>}
        </section>

        <section>
          <div className="row between">
            <h3>4 · Significance</h3>
            <button className="btn btn-ghost btn-sm" onClick={() => setShowAdvanced((s) => !s)} aria-expanded={showAdvanced}>
              {showAdvanced ? 'Hide' : 'Show'} per-tool settings
            </button>
          </div>
          <Field label="Keep terms with corrected p-value below" hint="0.05 is the usual choice. Each tool applies its default multiple-testing correction.">
            <input className="input input-narrow" type="number" min="0.0001" max="1" step="0.01" value={threshold} onChange={(e) => setThreshold(Number(e.target.value))} />
          </Field>
          {showAdvanced && (
            <div className="per-tool">
              {[...tools, ...(customIds.length ? ['custom'] : [])].map((k) => {
                const t = k === 'custom' ? { key: 'custom', name: 'Custom GMT', metrics: config?.customSourceTool.metrics ?? [], supportsBackground: true, defaultMetricGenome: 'BH' } : toolCfg(k)!
                const s = perTool[k] ?? {}
                return (
                  <fieldset key={k} className="tool-settings">
                    <legend><ToolLogo tool={t.key} size={16} /> {t.name}</legend>
                    <Field label="Correction method">
                      <select className="input" value={s.correction ?? t.defaultMetricGenome} onChange={(e) => setTool(k, { correction: e.target.value })}>
                        {t.metrics.map((m) => <option key={m.value} value={m.value}>{METRIC_HELP[m.value] ?? m.label}</option>)}
                      </select>
                    </Field>
                    <Field label="Threshold">
                      <input className="input input-narrow" type="number" min="0.0001" max="1" step="0.01" value={s.threshold ?? threshold} onChange={(e) => setTool(k, { threshold: Number(e.target.value) })} />
                    </Field>
                    {paradigm === 'ORA' && <Field label="Background (statistical universe)" hint={!t.supportsBackground ? 'This tool always uses its own background.' : mixedOrganisms ? 'A background list is used only for the lists of its own organism. The others use the whole genome.' : 'By default, the background chosen above for all tools. Pick another one for this tool only.'}>
                      <select className="input" disabled={!t.supportsBackground} value={t.supportsBackground ? s.backgroundListId ?? '' : GENOME} onChange={(e) => setTool(k, { backgroundListId: e.target.value || undefined })}>
                        <option value="">Same as for all tools ({bgList ? bgList.name : 'whole genome'})</option>
                        <option value={GENOME}>Whole genome (tool default)</option>
                        {backgroundOptions.map((l) => <option key={l.id} value={l.id}>{l.name} ({l.size.toLocaleString()} IDs)</option>)}
                      </select>
                    </Field>}
                  </fieldset>
                )
              })}
            </div>
          )}
        </section>
        <ErrorNote error={start.error} />
        {progress && <BusyBar label={progress} expect={6} />}
        {showBgUpload && list && <BackgroundModal organismTaxId={list.organismTaxId} organismName={list.organismName.replace(/ \[NCBI.*$/, '')}
          lists={lists} analysedIds={listIds} onClose={() => setShowBgUpload(false)} onCreated={(id) => setBackground(id)} />}
        {showGmt && <GmtModal onClose={() => setShowGmt(false)} onCreated={(id) => setCustomIds((c) => [...c, id])} />}
        {showSignature && <SignatureModal onClose={() => setShowSignature(false)} onCreated={(id) => setCustomIds((c) => [...c, id])} />}
        {result && (
          <Note kind={result.skipped.length ? 'warning' : 'success'}>
            {result.created.length > 0 && `Started ${result.created.length} run(s). `}
            {result.reused.length > 0 && `${result.reused.length} identical run(s) already exist and were reused. `}
            {result.skipped.map((s) => `${s.tool}: ${s.reason}`).join(' ')}
          </Note>
        )}
      </div>
    </Modal>
  )
}

/** Paste or upload a background (the genes an experiment measured). Saved as a list marked as a background, for the organism of the lists being analysed. */
function BackgroundModal({ organismTaxId, organismName, lists, analysedIds, onClose, onCreated }: { organismTaxId: number; organismName: string; /** The workspace's lists, to start from one. */ lists: AnalyteList[]; analysedIds: string[]; onClose: () => void; onCreated: (listId: string) => void }) {
  const [name, setName] = useState('My background')
  // A list of the workspace loaded as it is: used directly instead of saving a copy.
  const [from, setFrom] = useState<{ id: string; text: string } | null>(null)
  const [loading, setLoading] = useState('')
  const [text, setText] = useState('')
  const [fileName, setFileName] = useState('')
  const [firstColumn, setFirstColumn] = useState(false)
  const [skipFirstRow, setSkipFirstRow] = useState(false)
  const [busy, setBusy] = useState(false)
  const [err, setErr] = useState<unknown>(null)
  const { data: config } = useConfig()
  const invalidate = useInvalidateWorkspace()
  const max = config?.limits?.maxRankedIds ?? 60000
  const ids = useMemo(() => parseBackgroundIds(text, firstColumn, skipFirstRow), [text, firstColumn, skipFirstRow])
  const load = (t: string) => { setText(t); const l = backgroundLayout(t); setFirstColumn(l.table); setSkipFirstRow(l.header) }
  const several = useMemo(() => backgroundLayout(text).several, [text])
  const unusable = (l: AnalyteList) => analysedIds.includes(l.id) ? 'being analysed' : l.organismTaxId !== organismTaxId ? 'another organism' : null
  const fromList = async (id: string) => {
    const l = lists.find((x) => x.id === id); if (!l) return
    setLoading('list'); setErr(null)
    try {
      const full = await api<AnalyteList>(`/lists/${id}`)
      const t = (full.ids ?? []).join('\n')
      setText(t); setFirstColumn(false); setSkipFirstRow(false); setFileName(''); setName(isBackgroundList(l) ? l.name : `${l.name} (background)`.slice(0, 80))
      setFrom({ id, text: t })
    } catch (e) { setErr(e) } finally { setLoading('') }
  }
  const example = async () => {
    setLoading('example'); setErr(null)
    try {
      const ex = await api<{ text: string }>('/inputs/examples/background')
      load(ex.text); setFileName(''); setFrom(null); setName('Example background (liver tumour vs normal)')
    } catch (e) { setErr(e) } finally { setLoading('') }
  }
  const save = async () => {
    if (from && from.text === text && !firstColumn && !skipFirstRow) { onCreated(from.id); onClose(); return }
    setBusy(true); setErr(null)
    try {
      const l = await api<{ id: string }>('/lists', { body: { name: name.trim(), ids, organismTaxId, uniqueName: true, meta: { source: 'upload', role: 'background' } } })
      await invalidate(); onCreated(l.id); onClose()
    } catch (e) { setErr(e) } finally { setBusy(false) }
  }
  return (
    <Modal title="Upload a background list" onClose={onClose} palette={false}
      subtitle="The background is the set of genes your list was picked from: usually every gene your experiment could detect (e.g. all expressed genes of an RNA-seq, or all genes on an array)."
      footer={<>
        <button className="btn btn-ghost" onClick={onClose}>Cancel</button>
        <button className="btn btn-primary" disabled={busy || ids.length < 10 || ids.length > max || !name.trim()} onClick={save}>
          {busy ? 'Saving…' : loading === 'list' ? 'Loading…' : `Use as background (${ids.length.toLocaleString()} IDs)`}</button>
      </>}>
      <p className="small">Organism: <strong>{organismName}</strong> (the organism of the lists you are analysing). Use the same kind of IDs as your lists; each tool maps them as it maps your list.</p>
      <div className="row wrap">
        <label className="field grow"><span className="field-label">Start from one of your lists</span>
          <select className="input" aria-label="Start from one of your lists" value={from?.id ?? ''} disabled={!!loading} onChange={(e) => e.target.value && fromList(e.target.value)}>
            <option value="">{lists.length ? 'Choose a list…' : 'No lists in this workspace yet'}</option>
            {lists.map((l) => <option key={l.id} value={l.id} disabled={!!unusable(l)}>{l.name} ({l.size.toLocaleString()} IDs){unusable(l) ? ` · ${unusable(l)}` : ''}</option>)}
          </select></label>
        {organismTaxId === 9606 && <button type="button" className="btn btn-ghost btn-sm" disabled={!!loading} onClick={example}
          title="All genes measured in the liver tumour vs normal experiment that the gene-list example comes from">{loading === 'example' ? 'Loading…' : 'Load example'}</button>}
      </div>
      <label className="field"><span className="field-label">Name</span>
        <input className="input" value={name} maxLength={80} onChange={(e) => setName(e.target.value)} /></label>
      <label className="field"><span className="field-label">…or a file <span className="muted small">.txt, .csv or .tsv: one ID per line, or a table with the IDs in its first column</span></span>
        <input type="file" accept=".txt,.csv,.tsv,.tab" onChange={(e) => {
          const f = e.target.files?.[0]; if (!f) return
          setFileName(f.name); setFrom(null); if (name === 'My background') setName(f.name.replace(/\.[^.]+$/, '').slice(0, 80))
          f.text().then(load)
        }} /></label>
      <label className="field"><span className="field-label">…or paste the IDs</span>
        <textarea className="input mono" rows={8} value={text} onChange={(e) => { setFileName(''); setText(e.target.value); if (!text) load(e.target.value) }} placeholder={'TP53\nGAPDH\nACTB\n…'} aria-label="Background IDs" /></label>
      <div className="row wrap">
        <label className="check"><input type="checkbox" checked={firstColumn} onChange={(e) => setFirstColumn(e.target.checked)} /> Only the first column</label>
        <label className="check"><input type="checkbox" checked={skipFirstRow} onChange={(e) => setSkipFirstRow(e.target.checked)} /> Skip the first row (header)</label>
      </div>
      <p className="muted small">{text ? `${ids.length.toLocaleString()} unique IDs${fileName ? ` in ${fileName}` : ''}.` : 'No IDs yet.'}{ids.length > 0 && ` First: ${ids.slice(0, 5).join(', ')}${ids.length > 5 ? ', …' : ''}`}</p>
      {several && <Note kind="info">{firstColumn
        ? 'Read as a table: only the first ID of each line is used. If every cell is an ID, untick “Only the first column”.'
        : 'Read as several IDs per line: every cell is used. If this is a table with the IDs in its first column, tick “Only the first column”.'}</Note>}
      {ids.length > max && <Note kind="warning">A background can hold up to {max.toLocaleString()} IDs.</Note>}
      {text && ids.length < 10 && <Note kind="warning">A background needs at least 10 IDs.</Note>}
      <p className="muted small">Your list's own genes should be in the background; tools leave out list genes that are not. Enrichr and Reactome cannot use your own background, so they cannot be picked while one is chosen.</p>
      <ErrorNote error={err} />
    </Modal>
  )
}

/** Upload a collection of gene sets (GMT) to test lists against; opened from the New run panel. */
/** One signature: a name and its genes, pasted or from a file. Saved as a custom source with one gene set. */
function SignatureModal({ onClose, onCreated }: { onClose: () => void; onCreated: (sourceId: string) => void }) {
  const [name, setName] = useState('My signature')
  const [genes, setGenes] = useState('')
  const [err, setErr] = useState<unknown>(null)
  const invalidate = useInvalidateWorkspace()
  const n = useMemo(() => new Set(genes.split(/[\s,;]+/).map((g) => g.trim().toUpperCase()).filter(Boolean)).size, [genes])
  return (
    <Modal title="Your own signature" onClose={onClose} palette={false}
      subtitle="A set of genes you want to test, e.g. a published signature, the up-regulated genes of another experiment or the markers of a cell type."
      footer={<>
        <button className="btn btn-ghost" onClick={onClose}>Cancel</button>
        <button className="btn btn-primary" disabled={n < 5 || !name.trim()} onClick={() =>
          api<{ id: string }>('/sources', { body: { name: name.trim(), genes } }).then((s) => { invalidate(); onCreated(s.id); onClose() }).catch(setErr)}>
          Add signature ({n} gene{n === 1 ? '' : 's'})</button>
      </>}>
      <label className="field"><span className="field-label">Name</span>
        <input className="input" value={name} maxLength={80} onChange={(e) => setName(e.target.value)} /></label>
      <label className="field"><span className="field-label">Genes <span className="muted small">one per line, or separated by commas or spaces; at least 5</span></span>
        <textarea className="input mono" rows={8} value={genes} onChange={(e) => setGenes(e.target.value)} placeholder={'FKBP5\nTSC22D3\nPER1\nKLF15\nZBTB16'} aria-label="Signature genes" /></label>
      <label className="field"><span className="field-label">…or a file</span>
        <input type="file" accept=".txt,.csv,.tsv" onChange={(e) => e.target.files?.[0]?.text().then(setGenes)} /></label>
      <p className="muted small">Use the same kind of IDs as your lists (gene symbols work for most). With a ranked list, GSEA asks whether these genes sit at the top or the bottom of your ranking; open the run's <em>GSEA enrichment plot</em> to see it. With a plain list, Flame tests the overlap (ORA).</p>
      <ErrorNote error={err} />
    </Modal>
  )
}

function GmtModal({ onClose, onCreated }: { onClose: () => void; onCreated?: (sourceId: string) => void }) {
  const [name, setName] = useState('My gene sets')
  const [text, setText] = useState('')
  const [err, setErr] = useState<unknown>(null)
  const invalidate = useInvalidateWorkspace()
  const sets = useMemo(() => text.split(/\r?\n/).filter((l) => l.split('\t').length >= 3).length, [text])
  return (
    <Modal title="Upload your own pathway sets (GMT)" onClose={onClose} palette={false}
      subtitle="A GMT file holds many named gene sets, one per line. Enrichment tests your list against each of them, as it does for GO terms or KEGG pathways."
      footer={<>
        <button className="btn btn-ghost" onClick={onClose}>Cancel</button>
        <button className="btn btn-primary" disabled={!sets} onClick={() =>
          api<{ id: string }>('/sources', { body: { name, text } }).then((s) => { invalidate(); onCreated?.(s.id); onClose() }).catch(setErr)}>Add collection ({sets} gene sets)</button>
      </>}>
      <Note kind="info">
        <strong>Use this for</strong> your own pathways, published signatures or a collection Flame does not offer (e.g. MSigDB Hallmark). <strong>Not for a background:</strong> to restrict the statistical universe, use <em>Upload a background list…</em> under <em>Background</em> in this panel. <strong>Works with</strong> over-representation (ORA) and, for ranked lists, GSEA runs.
      </Note>
      <p className="small">Format: each line is <code>set ID ⇥ description ⇥ gene ⇥ gene …</code> (tab-separated, no header). The gene IDs must be of the same type as the IDs in your lists. <a href={`${API_BASE}/inputs/examples/gmt/file`}>Download an example file</a> (MSigDB Hallmark).</p>
      <label className="field"><span className="field-label">Name of the collection</span>
        <input className="input" value={name} maxLength={80} onChange={(e) => setName(e.target.value)} /></label>
      <div className="row end">
        <button type="button" className="btn btn-ghost btn-sm" onClick={() => api<{ text: string }>('/inputs/examples/gmt').then((ex) => { setText(ex.text); setName('MSigDB Hallmark (example)') }).catch(setErr)}>
          Load example (MSigDB Hallmark, 50 sets)</button>
      </div>
      <label className="field"><span className="field-label">GMT file</span>
        <input type="file" accept=".gmt,.txt,.tsv" onChange={(e) => e.target.files?.[0]?.text().then(setText)} /></label>
      <TableTextArea rows={9} value={text} onChange={setText} maxCols={250} header={false} placeholder={'HALLMARK_APOPTOSIS\tapoptosis\tCASP3\tCASP8\tBAX\tBCL2L11\tFAS\t…\nHALLMARK_HYPOXIA\thypoxia\tVEGFA\tSLC2A1\tPGK1\tLDHA\tADM\t…\nHALLMARK_GLYCOLYSIS\tglycolysis\tHK2\tPFKP\tALDOA\tENO1\tPKM\tLDHA\t…\nHALLMARK_P53_PATHWAY\tp53 pathway\tCDKN1A\tMDM2\tBAX\tGADD45A\tSESN1\t…\nHALLMARK_TNFA_SIGNALING_VIA_NFKB\tTNF-alpha signaling via NF-kB\tNFKBIA\tTNFAIP3\tJUN\tFOS\tIL6\t…\nHALLMARK_INTERFERON_GAMMA_RESPONSE\tinterferon gamma response\tSTAT1\tIRF1\tCXCL10\tIDO1\t…\nHALLMARK_MYC_TARGETS_V1\tMYC targets v1\tNPM1\tCDK4\tLDHA\tHSPD1\tEIF4A1\t…'} ariaLabel="GMT content" />
      <ErrorNote error={err} />
    </Modal>
  )
}
