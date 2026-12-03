import { useQuery } from '@tanstack/react-query'
import { useEffect, useMemo, useRef, useState } from 'react'
import type { PDFDocumentProxy } from 'pdfjs-dist'
import workerUrl from 'pdfjs-dist/build/pdf.worker.min.mjs?url'
import { api, saveText } from '../../api/client'
import type { AnalyteList } from '../../api/types'
import { BusyBar, ErrorNote, Note, OrganismPicker, Segmented } from '../../components/ui'
import { isHttpUrl, toCsv } from '../../lib/format'
import { annotatePdf, findMentions, locate, mergeBoxes, textChunks, textLayerString, type PdfMark, type RGB } from '../../lib/pdfText'
import { saveXlsx } from '../../lib/xlsx'
import { SaveList } from './InputModal'
import { PDF_EXAMPLES, fetchExamplePdf } from './pdfExamples'
import { EXPORT_COLUMNS, countMentions, entityRows, exportRows, exportSheets, pageRanges, sortRows, type EntityRow, type EntitySortKey } from './pdfEntities'

type Kind = 'genes' | 'chemicals' | 'organisms' | 'process' | 'component' | 'function' | 'tissues' | 'diseases' | 'environments' | 'phenotypes'
interface Entity { name: string; kind: Kind; id: string; url: string }

const KINDS: { id: Kind; label: string; color: string }[] = [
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
const KIND = Object.fromEntries(KINDS.map((k) => [k.id, k])) as Record<Kind, (typeof KINDS)[number]>
const rgb = (hex: string): RGB => [1, 3, 5].map((i) => parseInt(hex.slice(i, i + 2), 16) / 255) as RGB
const MAX_PAGES = 150
const MAX_FILES = 10
const MAX_BYTES = 50 * 1024 * 1024
const BASE = `${import.meta.env.BASE_URL}pdfjs/`
/** Summaries shown at once in a highlight's popup (an ambiguous name can have many entries). */
const POPUP_SUMMARIES = 3

/** One highlighted mention on a page: its boxes (CSS px of the shown page) and the same in PDF points. */
interface Hit { key: string; kind: Kind; name: string; boxes: { left: number; top: number; width: number; height: number }[]; pdf: [number, number, number, number][] }
/** What to annotate a document with: the organism (for gene names) and the entity types. */
interface Options { organism: number; kinds: Set<Kind> }
const sameOptions = (a: Options, b: Options) => a.organism === b.organism && a.kinds.size === b.kinds.size && [...a.kinds].every((k) => b.kinds.has(k))

/** Organism and entity types, with Select all / Select none; `action` is shown after them. */
function OptionsRow({ value, onChange, action }: { value: Options; onChange: (o: Options) => void; action?: React.ReactNode }) {
  const setKinds = (kinds: Set<Kind>) => onChange({ ...value, kinds })
  return (
    <div className="stack-sm pdfdoc-options">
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
    </div>
  )
}

interface Summary { title: string; summary: string; source: string; sourceUrl: string }
/** What an entity is, from the database that defines it (asked when shown; kept for the session). */
function EntitySummary({ kind, id }: { kind: Kind; id: string }) {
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

/** One sortable table of a kind's entities; a click on a name shows what it is. */
function EntityTable({ kind, rows, total, chosen, onToggle, onAll }: {
  kind: (typeof KINDS)[number]; rows: EntityRow[]; total: number
  chosen?: Set<string>; onToggle?: (id: string) => void; onAll?: (ids: string[] | null) => void
}) {
  const [sort, setSort] = useState<{ by: EntitySortKey; dir: 1 | -1 }>({ by: 'mentions', dir: -1 })
  const [open, setOpen] = useState<Set<string>>(new Set())
  const sorted = useMemo(() => sortRows(rows, sort.by, sort.dir), [rows, sort])
  const th = (by: EntitySortKey, label: string, num = false) => (
    <th aria-sort={sort.by === by ? (sort.dir === 1 ? 'ascending' : 'descending') : 'none'} className={num ? 'num' : undefined}>
      <button className="th-btn" onClick={() => setSort((s) => (s.by === by ? { by, dir: (s.dir * -1) as 1 | -1 } : { by, dir: by === 'mentions' ? -1 : 1 }))}>
        {label}{sort.by === by ? (sort.dir === 1 ? ' ▲' : ' ▼') : ''}
      </button>
    </th>
  )
  const cols = chosen ? 6 : 5
  return (
    <details className="pdfdoc-etable" open>
      <summary>
        <span className="pdfdoc-swatch" style={{ background: kind.color }} /> <strong>{kind.label}</strong>{' '}
        <span className="muted small">{rows.length === total ? rows.length : `${rows.length} of ${total} (filtered)`}</span>
      </summary>
      {chosen && onAll && (
        <div className="row"><button className="btn btn-ghost btn-sm" onClick={() => onAll(rows.map((r) => r.id))}>Select all</button>
          <button className="btn btn-ghost btn-sm" onClick={() => onAll(null)}>None</button></div>
      )}
      <div className="table-scroll fetch-table"><table className="table compact">
        <thead><tr>{chosen && <th aria-label="Use" />}{th('name', 'Name in the document')}{th('id', 'ID')}{th('mentions', 'Mentions', true)}{th('page', 'Pages')}<th>Note</th></tr></thead>
        <tbody>{sorted.map((r) => {
          const k = r.id
          return [
            <tr key={k} className={chosen?.has(r.id) ? 'selected' : ''}>
              {chosen && <td><input type="checkbox" checked={chosen.has(r.id)} aria-label={`Use ${r.names.join(', ')}`} onChange={() => onToggle?.(r.id)} /></td>}
              <td><button className="link-btn" aria-expanded={open.has(k)} title="What is this?"
                onClick={() => setOpen((s) => { const n = new Set(s); if (n.has(k)) n.delete(k); else n.add(k); return n })}>{open.has(k) ? '▾' : '▸'} {r.names.join(', ')}</button></td>
              <td>{isHttpUrl(r.url) ? <a href={r.url} target="_blank" rel="noopener noreferrer">{r.id}</a> : r.id}</td>
              <td className="num">{r.mentions}</td>
              <td className="small">{pageRanges(r.pages)}</td>
              <td className="small">{r.ambiguous && <span className="tm-flag tm-amb" title="The name matches several entries: check before using">ambiguous</span>}</td>
            </tr>,
            open.has(k) && <tr key={`${k}-summary`} className="pdfdoc-summary-row"><td colSpan={cols}><EntitySummary kind={kind.id} id={r.id} /></td></tr>,
          ]
        })}</tbody>
      </table></div>
    </details>
  )
}

/**
 * One PDF in its own tab: its options (organism, entity types), and two views of it. The viewer
 * draws the pages exactly as in the file (PDF.js) with every name the EXTRACT tagger recognises
 * highlighted on top; the entities view lists them as sortable tables per type, with exports.
 * Clicking a highlight or a name shows what it is (a summary from its database). The file stays
 * in the browser; only its text is sent to the tagger.
 */
function PdfDocument({ source, initial, active, onCreated, onStatus, onOptions }: {
  source: File; initial: Options; active: boolean
  onCreated: (l: AnalyteList) => void; onStatus: (s: { busy: boolean; entities: number | null; error: boolean }) => void
  onOptions: (o: Options) => void
}) {
  const [file, setFile] = useState<{ name: string; bytes: Uint8Array } | null>(null)
  const [pdf, setPdf] = useState<PDFDocumentProxy | null>(null)
  const [pageTexts, setPageTexts] = useState<string[] | null>(null)
  const [entities, setEntities] = useState<Entity[] | null>(null)
  const [busy, setBusy] = useState<string | null>(null)
  const [err, setErr] = useState<unknown>(null)
  const [options, setOptionsState] = useState<Options>(initial)
  const [used, setUsed] = useState<Options>(initial)       // what the shown entities were found with
  const [view, setView] = useState<'viewer' | 'entities'>('viewer')
  const [shown, setShown] = useState<Set<Kind>>(new Set(KINDS.map((k) => k.id)))
  const [hits, setHits] = useState<Record<number, Hit[]>>({})
  const [popup, setPopup] = useState<{ page: number; x: number; y: number; key: string } | null>(null)
  const [chosen, setChosen] = useState<Set<string>>(new Set())
  const [filter, setFilter] = useState('')
  const [width, setWidth] = useState(860)
  const wrap = useRef<HTMLDivElement>(null)
  const setOptions = (o: Options) => { setOptionsState(o); onOptions(o) }

  useEffect(() => {
    const el = wrap.current
    if (!el) return
    // A hidden viewer measures 0: keep the last width, so the pages are not redrawn small.
    const ro = new ResizeObserver(() => { if (el.clientWidth > 0) setWidth(Math.max(320, Math.min(1100, el.clientWidth - 2))) })
    ro.observe(el)
    return () => ro.disconnect()
  }, [pdf, active])

  const open = async (f: File) => {
    setErr(null); setEntities(null); setHits({}); setPdf(null); setPageTexts(null); setPopup(null)
    if (f.size > MAX_BYTES) { setErr(new Error('The PDF is larger than the 50 MB limit.')); return }
    setBusy('Reading the PDF')
    try {
      const bytes = new Uint8Array(await f.arrayBuffer())
      const pdfjs = await import('pdfjs-dist')
      pdfjs.GlobalWorkerOptions.workerSrc = workerUrl
      const doc = await pdfjs.getDocument({ data: bytes.slice(), cMapUrl: `${BASE}cmaps/`, cMapPacked: true, standardFontDataUrl: `${BASE}standard_fonts/`,
        wasmUrl: `${BASE}wasm/`, iccUrl: `${BASE}iccs/` }).promise
      const texts: string[] = []
      for (let i = 1; i <= Math.min(doc.numPages, MAX_PAGES); i++) {
        const tc = await (await doc.getPage(i)).getTextContent()
        texts.push(tc.items.map((it) => ('str' in it ? it.str + (it.hasEOL ? '\n' : '') : '')).join(''))
      }
      setFile({ name: f.name, bytes }); setPdf(doc); setPageTexts(texts)
    } catch (e) {
      setErr(e instanceof Error && /password/i.test(e.message) ? new Error('This PDF is password-protected.') : e)
    } finally { setBusy(null) }
  }

  const chars = pageTexts?.reduce((s, t) => s + t.length, 0) ?? 0
  const annotate = async () => {
    if (!pageTexts || !options.kinds.size) return   // nothing to look for: the options ask for a type
    const run = options
    setBusy('Recognising entities with the EXTRACT tagger'); setErr(null); setHits({}); setPopup(null)
    try {
      // A long PDF goes to the tagger in parts (it takes at most 500,000 characters at a time); same entities are merged.
      const parts = textChunks(pageTexts), seen = new Set<string>(), found: Entity[] = []
      for (const [i, text] of parts.entries()) {
        if (parts.length > 1) setBusy(`Recognising entities with the EXTRACT tagger (part ${i + 1} of ${parts.length})`)
        const r = await api<{ entities: Entity[] }>('/inputs/textmining/annotate', { body: { text, organismTaxId: run.organism, kinds: [...run.kinds] } })
        for (const e of r.entities) { const k = `${e.kind}\u0001${e.name}\u0001${e.id}`; if (!seen.has(k)) { seen.add(k); found.push(e) } }
      }
      setEntities(found); setUsed(run)
      setShown(new Set(run.kinds))
    } catch (e) { setErr(e) } finally { setBusy(null) }
  }
  useEffect(() => { if (pageTexts && chars >= 20) annotate() // annotate as soon as a PDF with text is open
    // eslint-disable-next-line react-hooks/exhaustive-deps
  }, [pageTexts])
  useEffect(() => { open(source) // eslint-disable-next-line react-hooks/exhaustive-deps
  }, [source])
  // Free the document's memory when its tab is closed.
  const pdfRef = useRef<PDFDocumentProxy | null>(null); pdfRef.current = pdf
  useEffect(() => () => { pdfRef.current?.loadingTask.destroy().catch(() => {}) }, [])

  // Entities by kind + name (a name can have several IDs: ambiguous), their mentions per page and the table rows.
  const byKey = useMemo(() => {
    const m = new Map<string, Entity[]>()
    for (const e of entities ?? []) { const k = `${e.kind}\u0001${e.name}`; m.set(k, [...(m.get(k) ?? []), e]) }
    return m
  }, [entities])
  const mentions = useMemo(() => (pageTexts && entities ? countMentions(pageTexts, entities) : new Map<string, { count: number; pages: number[] }>()), [pageTexts, entities])
  const rows = useMemo(() => (entities ? entityRows(entities, mentions) : []), [entities, mentions])
  const countByKind = useMemo(() => {
    const c = new Map<Kind, number>()
    for (const r of rows) c.set(r.kind as Kind, (c.get(r.kind as Kind) ?? 0) + r.mentions)
    return c
  }, [rows])
  // Genes found under an unambiguous name are selected for the gene list.
  useEffect(() => { setChosen(new Set(rows.filter((r) => r.kind === 'genes' && !r.ambiguous).map((r) => r.id))) }, [rows])

  const onStatusRef = useRef(onStatus); onStatusRef.current = onStatus
  useEffect(() => { onStatusRef.current({ busy: !!busy, entities: entities ? rows.length : null, error: !!err }) }, [busy, entities, rows, err])

  const needle = filter.trim().toLowerCase()
  const visibleRows = needle ? rows.filter((r) => r.id.toLowerCase().includes(needle) || r.names.some((n) => n.toLowerCase().includes(needle))) : rows
  const stem = (file?.name ?? 'document').replace(/\.pdf$/i, '')
  const kindsFound = KINDS.filter((k) => rows.some((r) => r.kind === k.id))
  const downloadPdf = async () => {
    if (!file) return
    setBusy('Writing the annotated PDF'); setErr(null)
    try {
      const marks = new Map<number, PdfMark[]>()
      for (const [p, hs] of Object.entries(hits)) {
        marks.set(Number(p) - 1, hs.filter((h) => shown.has(h.kind)).flatMap((h) => {
          const es = byKey.get(h.key) ?? []
          const note = `${h.name} (${KIND[h.kind].label})\n${es.map((e) => `${e.id}  ${e.url}`).join('\n')}${es.length > 1 ? '\nAmbiguous: the name matches several entries.' : ''}`
          return h.pdf.map((rect) => ({ rect, color: rgb(KIND[h.kind].color), text: note }))
        }))
      }
      const out = await annotatePdf(file.bytes, marks)
      const blob = new Blob([out as BlobPart], { type: 'application/pdf' })
      const a = document.createElement('a')
      a.href = URL.createObjectURL(blob); a.download = `${stem}_annotated.pdf`
      document.body.appendChild(a); a.click(); a.remove(); setTimeout(() => URL.revokeObjectURL(a.href), 5000)
    } catch (e) { setErr(e) } finally { setBusy(null) }
  }

  const pages = pdf ? Math.min(pdf.numPages, MAX_PAGES) : 0
  const pop = popup ? byKey.get(popup.key) ?? [] : []
  const changed = !sameOptions(options, used)
  const genes = visibleRows.filter((r) => r.kind === 'genes')
  return (
    <div className="stack-sm pdfdoc-doc" hidden={!active}>
      <OptionsRow value={options} onChange={setOptions} action={(
        <button className={`btn btn-sm ${changed && entities ? 'btn-secondary' : 'btn-ghost'}`} disabled={!options.kinds.size || !pageTexts || !!busy} onClick={annotate}
          title={changed ? 'Annotate this PDF with the organism and types chosen now' : 'Annotate this PDF again'}>Annotate again</button>
      )} />
      {busy && <BusyBar label={busy} expect={busy.startsWith('Recognising') ? Math.min(60, 6 + chars / 8000) : 6} />}
      <ErrorNote error={err} />
      {pdf && chars < 20 && <Note kind="warning">This PDF has no text layer (probably a scan), so there is no text to annotate.</Note>}
      {entities?.length === 0 && !busy && !err && <Note kind="warning">The EXTRACT tagger found no entities. If the text should have some, the tagger may not have answered. Press Annotate again to retry.</Note>}
      {entities && changed && <Note kind="info">The organism or entity types have changed since this PDF was annotated: press <em>Annotate again</em> to use them.</Note>}
      {pdf && (
        <div className="row wrap pdfdoc-bar">
          <Segmented label="View" value={view} onChange={(v) => { setView(v); setPopup(null) }}
            options={[{ value: 'viewer', label: 'Viewer' }, { value: 'entities', label: entities ? `Entities (${rows.length.toLocaleString()})` : 'Entities' }]} />
          <span className="small"><strong>{file?.name}</strong> · {pdf.numPages} page{pdf.numPages === 1 ? '' : 's'}{pdf.numPages > MAX_PAGES ? ` (first ${MAX_PAGES} of ${pdf.numPages} read)` : ''}{entities ? ` · ${rows.length.toLocaleString()} entities` : ''}</span>
          <span className="toolbar-spacer" />
          {view === 'viewer' && <button className="btn btn-primary btn-sm" disabled={!!busy || !Object.keys(hits).length} onClick={downloadPdf}>Download annotated PDF</button>}
        </div>
      )}

      <div className="stack-sm pdfdoc-viewer" hidden={view !== 'viewer'}>
        {entities && (
          <div className="row wrap pdfdoc-legend" role="group" aria-label="Highlighted types">
            {KINDS.filter((k) => used.kinds.has(k.id)).map((k) => (
              <label key={k.id} className="check small">
                <input type="checkbox" checked={shown.has(k.id)} onChange={(e) => setShown((s) => { const n = new Set(s); if (e.target.checked) n.add(k.id); else n.delete(k.id); return n })} />
                <span className="pdfdoc-swatch" style={{ background: k.color }} /> {k.label} <span className="muted">({countByKind.get(k.id) ?? 0})</span>
              </label>
            ))}
          </div>
        )}
        {pdf && active && (
          <div className="pdfdoc-pages" ref={wrap} onClick={(e) => { if (!(e.target as Element).closest('.pdfdoc-hl, .pdfdoc-pop')) setPopup(null) }}>
            {Array.from({ length: pages }, (_, i) => (
              <PdfPage key={`${file?.name}-${i}`} pdf={pdf} pageNumber={i + 1} width={width} entities={entities} shown={shown} visible={view === 'viewer'}
                onHits={(h) => setHits((cur) => ({ ...cur, [i + 1]: h }))}
                onPick={(key, x, y) => setPopup({ page: i + 1, x, y, key })}
                popup={popup?.page === i + 1 ? (
                  <div className="pdfdoc-pop" style={{ left: Math.max(0, Math.min(popup.x, width - 380)), top: popup.y + 6 }} role="group" aria-label="Entity">
                    <button className="pdfdoc-pop-x" aria-label="Close" onClick={() => setPopup(null)}>×</button>
                    <strong>{pop[0]?.name}</strong> <span className="muted small">{pop[0] && KIND[pop[0].kind].label}</span>
                    {pop.length > 1 && <div className="small muted">Ambiguous: {pop.length} entries share this name{pop.length > POPUP_SUMMARIES ? ` (summaries of the first ${POPUP_SUMMARIES} of ${pop.length}; all are in the Entities view)` : ''}</div>}
                    {pop.map((e, j) => (
                      <div key={e.id} className="pdfdoc-pop-entry">
                        <div className="small">{isHttpUrl(e.url) ? <a href={e.url} target="_blank" rel="noopener noreferrer">{e.id} ↗</a> : e.id}</div>
                        {j < POPUP_SUMMARIES && <EntitySummary kind={e.kind} id={e.id} />}
                      </div>
                    ))}
                    <div className="small muted">{mentions.get(popup.key)?.count ?? 0} mention{mentions.get(popup.key)?.count === 1 ? '' : 's'} in the document{mentions.get(popup.key)?.pages.length ? ` (pages ${pageRanges(mentions.get(popup.key)!.pages)})` : ''}</div>
                  </div>
                ) : null} />
            ))}
          </div>
        )}
      </div>

      <div className="stack-sm pdfdoc-entities" hidden={view !== 'entities'}>
        {!entities && <p className="muted small">{busy ? 'The entities appear here when the tagger has answered.' : 'No entities yet.'}</p>}
        {entities && rows.length > 0 && (<>
          <div className="row wrap pdfdoc-bar">
            <input className="input input-sm" type="search" placeholder="Filter by name or ID" value={filter} onChange={(e) => setFilter(e.target.value)} aria-label="Filter entities" />
            {needle && <span className="small muted">{visibleRows.length} of {rows.length} entities match</span>}
            <span className="toolbar-spacer" />
            <span className="small muted">Export all {rows.length.toLocaleString()}:</span>
            <button className="btn btn-ghost btn-sm" onClick={() => saveXlsx(exportSheets(rows, kindsFound), `${stem}_entities.xlsx`)}>Excel</button>
            <button className="btn btn-ghost btn-sm" onClick={() => saveText(toCsv(exportRows(rows, kindsFound), EXPORT_COLUMNS.map((k) => ({ key: k, label: k }))), `${stem}_entities.csv`, 'text/csv')}>CSV</button>
          </div>
          <p className="muted small">Click a name to see what it is. Mentions and pages are counted in the document's text; the tables sort by any column.</p>
          {kindsFound.map((k) => {
            const kr = visibleRows.filter((r) => r.kind === k.id)
            if (!kr.length) return null
            const total = rows.filter((r) => r.kind === k.id).length
            return k.id === 'genes'
              ? <EntityTable key={k.id} kind={k} rows={kr} total={total} chosen={chosen}
                  onToggle={(id) => setChosen((s) => { const n = new Set(s); if (n.has(id)) n.delete(id); else n.add(id); return n })}
                  onAll={(ids) => setChosen(ids ? new Set([...chosen, ...ids]) : new Set())} />
              : <EntityTable key={k.id} kind={k} rows={kr} total={total} />
          })}
          {needle && !visibleRows.length && <p className="muted small">No entity matches “{filter}”.</p>}
          {used.organism !== options.organism && genes.length > 0 && <Note kind="info">These genes were found for the organism used before. Press Annotate again to find them for the organism picked now.</Note>}
          {chosen.size > 0 && <SaveList ids={[...chosen]} defaultName={`Genes from ${stem}`.slice(0, 70)} organism={used.organism} idFormat="USERINPUT" showOrganism={false}
            meta={{ method: 'textmining-pdf', source: file?.name ?? 'PDF' }} onCreated={onCreated} />}
        </>)}
      </div>
    </div>
  )
}


interface Doc { id: string; file: File; initial: Options }
const DEFAULT_OPTIONS: Options = { organism: 9606, kinds: new Set(KINDS.map((k) => k.id)) }

/**
 * Annotate PDFs with EXTRACT, one tab per document, each with its own options and its viewer and
 * entity tables. New documents start with the options last used.
 */
export function PdfAnnotate({ onCreated }: { onCreated: (l: AnalyteList) => void }) {
  const [defaults, setDefaults] = useState<Options>(DEFAULT_OPTIONS)
  const [docs, setDocs] = useState<Doc[]>([])
  const [active, setActive] = useState<string | null>(null)
  const [status, setStatus] = useState<Record<string, { busy: boolean; entities: number | null; error: boolean }>>({})
  const [note, setNote] = useState<string | null>(null)
  const [example, setExample] = useState<{ loading: boolean; error: unknown }>({ loading: false, error: null })
  const add = (files: File[]) => {
    if (!files.length) return
    const pdfs = files.filter((f) => /\.pdf$/i.test(f.name) || f.type === 'application/pdf')
    const room = MAX_FILES - docs.length
    const taken = pdfs.slice(0, Math.max(0, room)).map((file, i) => ({ id: `${Date.now()}-${i}-${file.name}`, file, initial: defaults }))
    setNote(pdfs.length < files.length ? 'Only PDF files can be annotated here; the others were skipped.'
      : pdfs.length > room ? `At most ${MAX_FILES} PDFs at a time; ${pdfs.length - Math.max(0, room)} of ${pdfs.length} were not opened.` : null)
    if (!taken.length) return
    setDocs((d) => [...d, ...taken])
    setActive(taken[0].id)
  }
  // The example papers open like chosen PDFs; one that is already open is not opened twice.
  const loadExamples = async () => {
    const todo = PDF_EXAMPLES.filter((e) => !docs.some((d) => d.file.name === e.name))
    if (!todo.length) { setActive(docs.find((d) => d.file.name === PDF_EXAMPLES[0].name)?.id ?? active); return }
    setExample({ loading: true, error: null })
    try { add(await Promise.all(todo.map((e) => fetchExamplePdf(e)))); setExample({ loading: false, error: null }) }
    catch (e) { setExample({ loading: false, error: e }) }
  }
  const openExamples = PDF_EXAMPLES.filter((e) => docs.some((d) => d.file.name === e.name))
  const close = (id: string) => {
    setDocs((d) => {
      const i = d.findIndex((x) => x.id === id)
      const next = d.filter((x) => x.id !== id)
      if (active === id) setActive(next[Math.min(i, next.length - 1)]?.id ?? null)
      return next
    })
    setStatus((s) => { const n = { ...s }; delete n[id]; return n })
  }
  return (
    <div className="stack-sm pdfdoc">
      <div className="row wrap">
        <label className="btn btn-secondary btn-sm pdfdoc-pick">
          {docs.length ? 'Add PDFs' : 'Choose PDFs'}
          <input type="file" multiple accept="application/pdf,.pdf" aria-label="PDF files" disabled={docs.length >= MAX_FILES}
            onChange={(e) => { add(Array.from(e.target.files ?? [])); e.target.value = '' }} />
        </label>
        <button className="btn btn-ghost btn-sm" onClick={loadExamples} disabled={example.loading || docs.length >= MAX_FILES}
          title="Open two example papers (Nat Commun 2017 on NMI and IFP35; Mol Pharmacol 2013 on GPCR oligomerization)">Load example PDFs</button>
        {docs.length > 0 && <span className="small muted">{docs.length} of up to {MAX_FILES} PDFs open; each has its own options, viewer and entity tables.</span>}
      </div>
      {!docs.length && (<>
        <OptionsRow value={defaults} onChange={setDefaults} />
        <p className="muted small">Choose one or more PDFs (up to {MAX_FILES}), or <em>Load example PDFs</em> for two papers; each opens in its own tab, annotated with the organism and types above (you can change them per document). The <em>Viewer</em> shows the pages exactly as in the file, with every recognised name highlighted on top; <em>Entities</em> lists them in sortable tables to filter and export. Click a highlight or a name for a summary of what it is. The PDFs stay in your browser: only their text is sent to the EXTRACT tagger (JensenLab). Up to {MAX_PAGES} pages and 50 MB per file; scanned PDFs without a text layer are not supported yet.</p>
      </>)}
      {note && <Note kind="info">{note}</Note>}
      {example.loading && <BusyBar label="Loading the example PDFs" expect={4} />}
      <ErrorNote error={example.error} />
      {openExamples.length > 0 && (
        <p className="example-source"><strong>Example data:</strong>{' '}
          {openExamples.map((e, i) => (
            <span key={e.path}>{i > 0 && '; '}{e.cite}. <a href={`https://doi.org/${e.doi}`} target="_blank" rel="noopener noreferrer">doi:{e.doi}</a> ({e.license})</span>
          ))}.
        </p>
      )}
      {docs.length > 0 && (
        <div className="pdfdoc-tabs" role="tablist" aria-label="Documents">
          {docs.map((d) => {
            const st = status[d.id]
            return (
              <span key={d.id} className={`pdfdoc-tab${d.id === active ? ' active' : ''}`}>
                <button role="tab" aria-selected={d.id === active} title={d.file.name} onClick={() => setActive(d.id)}>
                  <span className="pdfdoc-tab-name">{d.file.name.replace(/\.pdf$/i, '')}</span>
                  <span className="muted small">{st?.busy ? ' …' : st?.error ? ' !' : st?.entities != null ? ` ${st.entities}` : ''}</span>
                </button>
                <button className="pdfdoc-tab-x" aria-label={`Close ${d.file.name}`} onClick={() => close(d.id)}>×</button>
              </span>
            )
          })}
        </div>
      )}
      {docs.map((d) => (
        <PdfDocument key={d.id} source={d.file} initial={d.initial} active={d.id === active} onCreated={onCreated} onOptions={setDefaults}
          onStatus={(st) => setStatus((s) => (s[d.id]?.busy === st.busy && s[d.id]?.entities === st.entities && s[d.id]?.error === st.error ? s : { ...s, [d.id]: st }))} />
      ))}
    </div>
  )
}

/** One page: canvas (exact look), PDF.js text layer, and the highlights computed on it. */
function PdfPage({ pdf, pageNumber, width, entities, shown, visible, onHits, onPick, popup }: {
  pdf: PDFDocumentProxy; pageNumber: number; width: number; entities: Entity[] | null; shown: Set<Kind>; visible: boolean
  onHits: (h: Hit[]) => void; onPick: (key: string, x: number, y: number) => void; popup: React.ReactNode
}) {
  const box = useRef<HTMLDivElement>(null)
  const canvas = useRef<HTMLCanvasElement>(null)
  const layer = useRef<HTMLDivElement>(null)
  const [size, setSize] = useState<{ w: number; h: number } | null>(null)
  const [ready, setReady] = useState(0)
  const [hits, setHits] = useState<Hit[]>([])
  const view = useRef<import('pdfjs-dist').PageViewport | null>(null)
  const onHitsRef = useRef(onHits); onHitsRef.current = onHits

  // Is the page on screen or close to it? Only those pages keep a drawn canvas: a canvas at
  // twice the pixel density takes ~25 MB, so 150 drawn pages could exhaust the tab.
  const [near, setNear] = useState(false)
  useEffect(() => {
    const el = box.current
    if (!el || typeof IntersectionObserver === 'undefined') { setNear(true); return }
    // The pages scroll inside the dialog: measure against that scroller, so the margin pre-draws the next pages.
    let root: HTMLElement | null = el.parentElement
    while (root && !/(auto|scroll)/.test(getComputedStyle(root).overflowY)) root = root.parentElement
    const io = new IntersectionObserver((es) => setNear(es.some((e) => e.isIntersecting)), { root, rootMargin: '1500px 0px' })
    io.observe(el)
    return () => io.disconnect()
  }, [])

  // The text layer (where names are found and highlighted) is built for every page.
  useEffect(() => {
    let cancelled = false
    ;(async () => {
      const pdfjs = await import('pdfjs-dist')
      const page = await pdf.getPage(pageNumber)
      const base = page.getViewport({ scale: 1 })
      const viewport = page.getViewport({ scale: width / base.width })
      if (cancelled || !layer.current || !box.current) return
      view.current = viewport
      setSize({ w: viewport.width, h: viewport.height })
      box.current.style.setProperty('--scale-factor', String(viewport.scale))
      box.current.style.setProperty('--total-scale-factor', String(viewport.scale))
      layer.current.replaceChildren()
      const tl = new pdfjs.TextLayer({ textContentSource: await page.getTextContent(), container: layer.current, viewport })
      if (cancelled) return
      await tl.render().catch(() => {})
      if (!cancelled) setReady((x) => x + 1)
    })().catch(() => {})
    return () => { cancelled = true }
  }, [pdf, pageNumber, width])

  // The picture of the page, drawn while it is near the screen and released when it is not.
  useEffect(() => {
    const c = canvas.current
    if (!c) return
    if (!near) { c.width = 0; c.height = 0; return }
    let cancelled = false
    let task: { cancel: () => void } | null = null
    ;(async () => {
      const page = await pdf.getPage(pageNumber)
      const base = page.getViewport({ scale: 1 })
      const viewport = page.getViewport({ scale: width / base.width })
      if (cancelled) return
      const dpr = Math.min(window.devicePixelRatio || 1, 2)
      c.width = Math.floor(viewport.width * dpr); c.height = Math.floor(viewport.height * dpr)
      c.style.width = `${viewport.width}px`; c.style.height = `${viewport.height}px`
      const r = page.render({ canvas: c, viewport, transform: dpr !== 1 ? [dpr, 0, 0, dpr, 0, 0] : undefined })
      task = r
      await r.promise.catch(() => {}) // cancelled when the page leaves the screen or the width changes
    })().catch(() => {})
    return () => { cancelled = true; task?.cancel() }
  }, [pdf, pageNumber, width, near])

  // Find the entities in the text layer and measure where they are.
  useEffect(() => {
    // A hidden viewer has no boxes to measure: keep the highlights and measure again when it is shown.
    if (!visible) return
    if (!ready || !entities || !layer.current || !box.current || !view.current) { setHits([]); return }
    const { text, nodes } = textLayerString(layer.current)
    // A name tagged as several kinds (e.g. insulin: gene and chemical) is a mention of each.
    const targets = new Map<string, { key: string; kind: Kind }[]>()
    for (const e of entities) { const k = `${e.kind}\u0001${e.name}`, l = targets.get(e.name) ?? []; if (!l.some((x) => x.key === k)) l.push({ key: k, kind: e.kind }); targets.set(e.name, l) }
    const mentions = findMentions(text, [...targets.keys()])
    const origin = box.current.getBoundingClientRect()
    const vp = view.current
    const out: Hit[] = []
    for (const m of mentions) {
      const a = locate(nodes, m.start), b = locate(nodes, m.end, true)
      if (!a || !b) continue
      const range = document.createRange()
      try { range.setStart(a.node, a.offset); range.setEnd(b.node, b.offset) } catch { continue }
      const boxes = mergeBoxes(Array.from(range.getClientRects()).filter((r) => r.width > 0.5 && r.height > 0.5)
        .map((r) => ({ left: r.left - origin.left, top: r.top - origin.top, width: r.width, height: r.height })))
      if (!boxes.length) continue
      const pdfBoxes = boxes.map((r) => {
        const [x1, y1] = vp.convertToPdfPoint(r.left, r.top + r.height), [x2, y2] = vp.convertToPdfPoint(r.left + r.width, r.top)
        return [Math.min(x1, x2), Math.min(y1, y2), Math.max(x1, x2), Math.max(y1, y2)] as [number, number, number, number]
      })
      for (const t of targets.get(m.name)!) out.push({ key: t.key, kind: t.kind, name: m.name, boxes, pdf: pdfBoxes })
    }
    setHits(out)
    onHitsRef.current(out)
  }, [ready, entities, visible])

  return (
    <div className="pdfdoc-page" ref={box} style={size ? { width: size.w, height: size.h } : { width, height: width * 1.3 }} data-page={pageNumber}>
      <canvas ref={canvas} />
      <div className="pdfdoc-hls" aria-hidden="true">
        {hits.filter((h) => shown.has(h.kind)).flatMap((h, i) => h.boxes.map((r, j) => (
          <div key={`${i}-${j}`} className="pdfdoc-hl" title={`${h.name} — ${KIND[h.kind].label}`}
            style={{ left: r.left - 1, top: r.top - 1, width: r.width + 2, height: r.height + 2, background: KIND[h.kind].color }}
            onClick={(e) => { e.stopPropagation(); onPick(h.key, r.left, r.top + r.height) }} />
        )))}
      </div>
      <div className="textLayer" ref={layer} />
      {popup}
      <span className="pdfdoc-pageno">{pageNumber}</span>
    </div>
  )
}
