/**
 * What "From text" → PDF document and → Spreadsheet share: the entity types and their colours,
 * the annotation settings (organism and types, in their own box), the highlight toggles of the
 * viewer, the entity tables (with other IDs, expand / collapse all and exports) and the summaries.
 */
import { useQuery } from '@tanstack/react-query'
import { useMemo, useState } from 'react'
import { api, saveText } from '../../api/client'
import type { AnalyteList } from '../../api/types'
import { Note, OrganismPicker } from '../../components/ui'
import { isHttpUrl, toCsv } from '../../lib/format'
import { saveXlsx } from '../../lib/xlsx'
import { SaveList } from './InputModal'
import { exportColumns, exportRows, exportSheets, pageRanges, sortRows, xrefKey, type EntityRow, type EntitySortKey, type ExportOptions, type Xref, type XrefMap } from './pdfEntities'

export type Kind = 'genes' | 'chemicals' | 'organisms' | 'process' | 'component' | 'function' | 'tissues' | 'diseases' | 'environments' | 'phenotypes'
export interface Entity { name: string; kind: Kind; id: string; url: string }

export const KINDS: { id: Kind; label: string; color: string }[] = [
  { id: 'genes', label: 'Genes / proteins', color: '#2563eb' },
  { id: 'chemicals', label: 'Chemicals', color: '#16a34a' },
  { id: 'diseases', label: 'Diseases', color: '#dc2626' },
  { id: 'tissues', label: 'Tissues', color: '#0891b2' },
  { id: 'organisms', label: 'Organisms', color: '#a16207' },
  { id: 'process', label: 'GO processes', color: '#9333ea' },
  { id: 'component', label: 'GO components', color: '#c026d3' },
  { id: 'function', label: 'GO functions', color: '#db2777' },
  { id: 'phenotypes', label: 'Phenotypes', color: '#ea580c' },
  { id: 'environments', label: 'Environments', color: '#65a30d' },
]
export const KIND = Object.fromEntries(KINDS.map((k) => [k.id, k])) as Record<Kind, (typeof KINDS)[number]>
/** Summaries shown at once in a highlight's popup (an ambiguous name can have many entries). */
export const POPUP_SUMMARIES = 3

/** What to annotate a document with: the organism (for gene names) and the entity types. */
export interface Options { organism: number; kinds: Set<Kind> }
export const sameOptions = (a: Options, b: Options) => a.organism === b.organism && a.kinds.size === b.kinds.size && [...a.kinds].every((k) => b.kinds.has(k))
export const DEFAULT_OPTIONS: Options = { organism: 9606, kinds: new Set(KINDS.map((k) => k.id)) }

/**
 * The annotation settings in their own box: organism and entity types, with Select all / Select
 * none, and `action` (Annotate again). Kept apart from the viewer's highlight toggles, which only
 * show or hide what was found.
 */
export function OptionsRow({ value, onChange, action, what = 'document' }: { value: Options; onChange: (o: Options) => void; action?: React.ReactNode; what?: string }) {
  const setKinds = (kinds: Set<Kind>) => onChange({ ...value, kinds })
  return (
    <fieldset className="stack-sm pdfdoc-options">
      <legend>Annotation settings</legend>
      <p className="muted small pdfdoc-options-hint">What the EXTRACT tagger looks for in this {what}.{action ? ' Changes apply when you press Annotate again.' : ''}</p>
      <OrganismPicker value={value.organism} onChange={(organism) => onChange({ ...value, organism })} label="Organism (for gene names)" />
      <div className="row wrap pdfdoc-kinds" role="group" aria-label="Entity types to recognise">
        {KINDS.map((k) => (
          <label key={k.id} className="check small">
            <input type="checkbox" checked={value.kinds.has(k.id)} onChange={(e) => { const n = new Set(value.kinds); if (e.target.checked) n.add(k.id); else n.delete(k.id); setKinds(n) }} />
            <span className="pdfdoc-swatch" style={{ background: k.color }} /> {k.label}
          </label>
        ))}
        <span className="row pdfdoc-kinds-all">
          <button className="btn btn-ghost btn-sm" disabled={value.kinds.size === KINDS.length} onClick={() => setKinds(new Set(KINDS.map((k) => k.id)))}>Select all</button>
          <button className="btn btn-ghost btn-sm" disabled={!value.kinds.size} onClick={() => setKinds(new Set())}>Select none</button>
        </span>
        {action}
      </div>
      {!value.kinds.size && <Note kind="info">Tick at least one entity type to annotate.</Note>}
    </fieldset>
  )
}

/** The viewer's highlight toggles: coloured chips (not the settings' checkboxes), with the count of mentions. */
export function ShowKinds({ kinds, shown, counts, onChange }: { kinds: Set<Kind>; shown: Set<Kind>; counts: Map<Kind, number>; onChange: (s: Set<Kind>) => void }) {
  const list = KINDS.filter((k) => kinds.has(k.id))
  return (
    <div className="pdfdoc-legend" role="group" aria-label="Highlighted types">
      <span className="small pdfdoc-legend-title">Highlight in the viewer:</span>
      {list.map((k) => {
        const on = shown.has(k.id)
        return (
          <button key={k.id} type="button" className={`pdfdoc-chip${on ? ' on' : ''}`} aria-pressed={on} style={{ ['--chip' as string]: k.color }}
            title={on ? `Hide the ${k.label.toLowerCase()} highlights` : `Show the ${k.label.toLowerCase()} highlights`}
            onClick={() => { const n = new Set(shown); if (on) n.delete(k.id); else n.add(k.id); onChange(n) }}>
            <span className="pdfdoc-swatch" style={{ background: k.color }} /> {k.label} <span className="pdfdoc-chip-n">{(counts.get(k.id) ?? 0).toLocaleString()}</span>
          </button>
        )
      })}
      <span className="pdfdoc-legend-all">
        <button type="button" className="btn btn-ghost btn-sm" disabled={list.every((k) => shown.has(k.id))} onClick={() => onChange(new Set(list.map((k) => k.id)))}>Show all</button>
        <button type="button" className="btn btn-ghost btn-sm" disabled={!list.some((k) => shown.has(k.id))} onClick={() => onChange(new Set())}>Hide all</button>
      </span>
    </div>
  )
}

interface Summary { title: string; summary: string; source: string; sourceUrl: string }
/** What an entity is, from the database that defines it (asked when shown; kept for the session). */
export function EntitySummary({ kind, id }: { kind: Kind; id: string }) {
  const q = useQuery({
    queryKey: ['entity-summary', kind, id],
    queryFn: () => api<Summary>('/inputs/textmining/describe', { body: { kind, id } }),
    staleTime: Infinity, gcTime: 60 * 60_000, retry: 1,
  })
  if (q.isPending) return <div className="pdfdoc-summary small muted">Looking up what this is…</div>
  if (q.error) return <div className="pdfdoc-summary small muted">No summary: {q.error instanceof Error ? q.error.message : 'the source did not answer.'}</div>
  const s = q.data
  return (
    <div className="pdfdoc-summary small">
      <div><strong>{s.title}</strong></div>
      {s.summary ? <p>{s.summary}</p> : <p className="muted">{s.source} has no description of this entry.</p>}
      <div className="muted">Source: {isHttpUrl(s.sourceUrl) ? <a href={s.sourceUrl} target="_blank" rel="noopener noreferrer">{s.source} ↗</a> : s.source}</div>
    </div>
  )
}

/** Kinds whose IDs get other identifiers (the rest already carry their usual ontology or taxonomy ID). */
const XREF_KINDS: Kind[] = ['genes', 'chemicals']

/** Other IDs found, and per kind how many IDs were asked and how many of those failed (the service did not answer). */
export interface XrefResult { xrefs: XrefMap; asked: Partial<Record<Kind, number>>; failed: Partial<Record<Kind, number>> }

/** Ask /textmining/xrefs for each kind's IDs (2,000 per request); IDs the server lists as failed are counted. */
export async function fetchXrefs(ids: Partial<Record<Kind, string[]>>, organism: number,
  ask: (body: { kind: Kind; ids: string[]; organismTaxId: number }) => Promise<{ xrefs?: Record<string, Xref[]>; failed?: string[] }>): Promise<XrefResult> {
  const out: XrefResult = { xrefs: new Map(), asked: {}, failed: {} }
  for (const k of XREF_KINDS) {
    const all = ids[k] ?? []
    if (!all.length) continue
    out.asked[k] = all.length
    for (let i = 0; i < all.length; i += 2000) {
      const r = await ask({ kind: k, ids: all.slice(i, i + 2000), organismTaxId: organism })
      for (const [id, xs] of Object.entries(r.xrefs ?? {})) out.xrefs.set(xrefKey(k, id), xs)
      if (r.failed?.length) out.failed[k] = (out.failed[k] ?? 0) + r.failed.length
    }
  }
  return out
}

/** What to say when some other IDs could not be looked up (null when all were). */
export function xrefsFailedNote(r: Pick<XrefResult, 'asked' | 'failed'>): string | null {
  const parts = XREF_KINDS.filter((k) => r.failed[k]).map((k) => `${r.failed[k]!.toLocaleString('en-US')} of ${(r.asked[k] ?? 0).toLocaleString('en-US')} ${k}`)
  if (!parts.length) return null
  return `The other IDs of ${parts.join(' and ')} could not be looked up (the service did not answer), so they have the tagger's ID only. Press Look up again to retry.`
}

/**
 * Other IDs of the genes and chemicals found (NCBI Gene, symbol, Ensembl gene, UniProt, HGNC... ;
 * ChEBI, ChEMBL, DrugBank, CAS, InChIKey), asked once per set of IDs and kept for the session.
 * An answer with failed look-ups is not kept: it is asked again on the next view, or with retry().
 */
export function useXrefs(entities: Entity[] | null, organism: number): { xrefs: XrefMap; loading: boolean; error: unknown; failedNote: string | null; retry: () => void } {
  const ids = useMemo(() => Object.fromEntries(XREF_KINDS.map((k) => [k, [...new Set((entities ?? []).filter((e) => e.kind === k).map((e) => e.id))].sort()])) as Record<string, string[]>, [entities])
  const q = useQuery({
    queryKey: ['entity-xrefs', organism, ids],
    enabled: !!entities && XREF_KINDS.some((k) => ids[k].length),
    queryFn: () => fetchXrefs(ids, organism, (body) => api<{ xrefs?: Record<string, Xref[]>; failed?: string[] }>('/inputs/textmining/xrefs', { body })),
    staleTime: (query) => (query.state.data && Object.keys(query.state.data.failed).length ? 0 : Infinity), gcTime: 60 * 60_000, retry: 1,
  })
  return { xrefs: q.data?.xrefs ?? new Map(), loading: q.isFetching, error: q.error, failedNote: q.data ? xrefsFailedNote(q.data) : null, retry: () => { void q.refetch() } }
}

/** Other IDs of one entity, as short links ("NCBI Gene 7157 · UniProt P04637"). The symbol is shown plain. */
function XrefList({ xs }: { xs: Xref[] }) {
  if (!xs.length) return null
  return (
    <span className="pdfdoc-xrefs">
      {xs.map((x, i) => (
        <span key={`${x.db}-${x.id}-${i}`} className="pdfdoc-xref">
          <span className="muted">{x.db}</span>{' '}
          {isHttpUrl(x.url) ? <a href={x.url} target="_blank" rel="noopener noreferrer">{x.id}</a> : <span>{x.id}</span>}
        </span>
      ))}
    </span>
  )
}

/** One sortable table of a kind's entities; a click on a name shows what it is. Opened and closed by its parent. */
function EntityTable({ kind, rows, total, open, onOpen, placeLabel, places, xrefs, xrefsLoading, chosen, onToggle, onAll }: {
  kind: (typeof KINDS)[number]; rows: EntityRow[]; total: number
  open: boolean; onOpen: (open: boolean) => void
  placeLabel: string; places: (units: number[]) => string
  xrefs: XrefMap; xrefsLoading: boolean
  chosen?: Set<string>; onToggle?: (id: string) => void; onAll?: (ids: string[] | null) => void
}) {
  const [sort, setSort] = useState<{ by: EntitySortKey; dir: 1 | -1 }>({ by: 'mentions', dir: -1 })
  const [shown, setShown] = useState<Set<string>>(new Set())
  const sorted = useMemo(() => sortRows(rows, sort.by, sort.dir), [rows, sort])
  const th = (by: EntitySortKey, label: string, num = false) => (
    <th aria-sort={sort.by === by ? (sort.dir === 1 ? 'ascending' : 'descending') : 'none'} className={num ? 'num' : undefined}>
      <button className="th-btn" onClick={() => setSort((s) => (s.by === by ? { by, dir: (s.dir * -1) as 1 | -1 } : { by, dir: by === 'mentions' ? -1 : 1 }))}>
        {label}{sort.by === by ? (sort.dir === 1 ? ' ▲' : ' ▼') : ''}
      </button>
    </th>
  )
  const withXrefs = XREF_KINDS.includes(kind.id)
  const cols = (chosen ? 6 : 5) + (withXrefs ? 1 : 0)
  return (
    <details className="pdfdoc-etable" open={open} onToggle={(e) => { const o = (e.currentTarget as HTMLDetailsElement).open; if (o !== open) onOpen(o) }}>
      <summary>
        <span className="pdfdoc-swatch" style={{ background: kind.color }} /> <strong>{kind.label}</strong>{' '}
        <span className="muted small">{rows.length === total ? rows.length : `${rows.length} of ${total} (filtered)`}</span>
      </summary>
      {open && (<>
        {chosen && onAll && (
          <div className="row"><button className="btn btn-ghost btn-sm" onClick={() => onAll(rows.map((r) => r.id))}>Select all</button>
            <button className="btn btn-ghost btn-sm" onClick={() => onAll(null)}>None</button></div>
        )}
        <div className="table-scroll fetch-table"><table className="table compact">
          <thead><tr>{chosen && <th aria-label="Use" />}{th('name', 'Name in the document')}{th('id', 'ID')}{withXrefs && <th>Other IDs</th>}{th('mentions', 'Mentions', true)}{th('page', placeLabel)}<th>Note</th></tr></thead>
          <tbody>{sorted.map((r) => {
            const k = r.id
            const xs = xrefs.get(xrefKey(r.kind, r.id)) ?? []
            return [
              <tr key={k} className={chosen?.has(r.id) ? 'selected' : ''}>
                {chosen && <td><input type="checkbox" checked={chosen.has(r.id)} aria-label={`Use ${r.names.join(', ')}`} onChange={() => onToggle?.(r.id)} /></td>}
                <td><button className="link-btn" aria-expanded={shown.has(k)} title="What is this?"
                  onClick={() => setShown((s) => { const n = new Set(s); if (n.has(k)) n.delete(k); else n.add(k); return n })}>{shown.has(k) ? '▾' : '▸'} {r.names.join(', ')}</button></td>
                <td>{isHttpUrl(r.url) ? <a href={r.url} target="_blank" rel="noopener noreferrer">{r.id}</a> : r.id}</td>
                {withXrefs && <td className="small">{xs.length ? <XrefList xs={xs} /> : <span className="muted">{xrefsLoading ? '…' : '—'}</span>}</td>}
                <td className="num">{r.mentions}</td>
                <td className="small">{places(r.pages)}</td>
                <td className="small">{r.ambiguous && <span className="tm-flag tm-amb" title="The name matches several entries: check before using">ambiguous</span>}</td>
              </tr>,
              shown.has(k) && <tr key={`${k}-summary`} className="pdfdoc-summary-row"><td colSpan={cols}><EntitySummary kind={kind.id} id={r.id} /></td></tr>,
            ]
          })}</tbody>
        </table></div>
      </>)}
    </details>
  )
}

/**
 * The Entities view: a filter, exports (Excel, CSV; with the other IDs), Expand all / Collapse all,
 * one table per type, and the genes to save as a list. `placeLabel` / `places` say where an
 * entity was found (PDF: pages; spreadsheet: rows).
 */
export function EntityTables({ rows, entities, organism, organismNow, stem, placeLabel = 'Pages', places = pageRanges, intro, saveMeta, onCreated }: {
  rows: EntityRow[]; entities: Entity[]; organism: number; organismNow: number; stem: string
  placeLabel?: string; places?: (units: number[]) => string; intro: string
  saveMeta: Record<string, unknown>; onCreated: (l: AnalyteList) => void
}) {
  const [filter, setFilter] = useState('')
  const [chosen, setChosen] = useState<Set<string>>(() => new Set(rows.filter((r) => r.kind === 'genes' && !r.ambiguous).map((r) => r.id)))
  const [closed, setClosed] = useState<Set<Kind>>(new Set())
  const { xrefs, loading, error, failedNote, retry } = useXrefs(entities, organism)
  // Genes found under an unambiguous name are selected for the gene list (again after a new annotation).
  const [rowsSeen, setRowsSeen] = useState(rows)
  if (rowsSeen !== rows) { setRowsSeen(rows); setChosen(new Set(rows.filter((r) => r.kind === 'genes' && !r.ambiguous).map((r) => r.id))) }

  const needle = filter.trim().toLowerCase()
  const hasNeedle = (r: EntityRow) => r.id.toLowerCase().includes(needle) || r.names.some((n) => n.toLowerCase().includes(needle))
    || (xrefs.get(xrefKey(r.kind, r.id)) ?? []).some((x) => x.id.toLowerCase().includes(needle))
  const visibleRows = needle ? rows.filter(hasNeedle) : rows
  const kindsFound = KINDS.filter((k) => rows.some((r) => r.kind === k.id))
  const opt: ExportOptions = { placeLabel, places, xrefs }
  const genes = visibleRows.filter((r) => r.kind === 'genes')
  return (
    <>
      <div className="row wrap pdfdoc-bar">
        <input className="input input-sm" type="search" placeholder="Filter by name or ID" value={filter} onChange={(e) => setFilter(e.target.value)} aria-label="Filter entities" />
        {needle && <span className="small muted">{visibleRows.length} of {rows.length} entities match</span>}
        <span className="row pdfdoc-expand">
          <button className="btn btn-ghost btn-sm" disabled={!closed.size} onClick={() => setClosed(new Set())}>Expand all</button>
          <button className="btn btn-ghost btn-sm" disabled={closed.size === kindsFound.length} onClick={() => setClosed(new Set(kindsFound.map((k) => k.id)))}>Collapse all</button>
        </span>
        <span className="toolbar-spacer" />
        <span className="small muted">Export all {rows.length.toLocaleString()}{loading ? ' (other IDs still loading)' : ''}:</span>
        <button className="btn btn-ghost btn-sm" onClick={() => saveXlsx(exportSheets(rows, kindsFound, opt), `${stem}_entities.xlsx`)}>Excel</button>
        <button className="btn btn-ghost btn-sm" onClick={() => saveText(toCsv(exportRows(rows, kindsFound, opt), exportColumns(rows, opt).map((k) => ({ key: k, label: k }))), `${stem}_entities.csv`, 'text/csv')}>CSV</button>
      </div>
      <p className="muted small">{intro} Genes and chemicals also get their other IDs (NCBI Gene, UniProt, HGNC…; ChEBI, ChEMBL, DrugBank…), from MyGene.info and PubChem.</p>
      {!!error && <Note kind="warning">The other IDs could not be looked up ({error instanceof Error ? error.message : 'the service did not answer'}); the tables and exports have the tagger's IDs only.</Note>}
      {!error && failedNote && !loading && (
        <Note kind="warning">{failedNote} <button className="btn btn-ghost btn-sm" onClick={retry}>Look up again</button></Note>
      )}
      {kindsFound.map((k) => {
        const kr = visibleRows.filter((r) => r.kind === k.id)
        if (!kr.length) return null
        const total = rows.filter((r) => r.kind === k.id).length
        const common = { kind: k, rows: kr, total, placeLabel, places, xrefs, xrefsLoading: loading,
          open: !closed.has(k.id), onOpen: (o: boolean) => setClosed((s) => { const n = new Set(s); if (o) n.delete(k.id); else n.add(k.id); return n }) }
        return k.id === 'genes'
          ? <EntityTable key={k.id} {...common} chosen={chosen}
              onToggle={(id) => setChosen((s) => { const n = new Set(s); if (n.has(id)) n.delete(id); else n.add(id); return n })}
              onAll={(ids) => setChosen(ids ? new Set([...chosen, ...ids]) : new Set())} />
          : <EntityTable key={k.id} {...common} />
      })}
      {needle && !visibleRows.length && <p className="muted small">No entity matches “{filter}”.</p>}
      {organism !== organismNow && genes.length > 0 && <Note kind="info">These genes were found for the organism used before. Press Annotate again to find them for the organism picked now.</Note>}
      {chosen.size > 0 && <SaveList ids={[...chosen]} defaultName={`Genes from ${stem}`.slice(0, 70)} organism={organism} idFormat="USERINPUT" showOrganism={false}
        meta={saveMeta} onCreated={onCreated} />}
    </>
  )
}
