import { useEffect, useMemo, useRef, useState } from 'react'
import { api } from '../../api/client'
import type { AnalyteList } from '../../api/types'
import { BusyBar, ErrorNote, Note, Segmented } from '../../components/ui'
import { isHttpUrl } from '../../lib/format'
import { findMentions, textChunks } from '../../lib/pdfText'
import { SHEET_FILE_ACCEPT, columnName, readSheetFile, rowPlaces, sheetTexts, sheetUnits, type SheetUnit } from '../../lib/sheetFile'
import { buildXlsx, type Sheet } from '../../lib/xlsx'
import type { ReadSheet } from '../../lib/xlsxRead'
import { DEFAULT_OPTIONS, EntitySummary, EntityTables, KIND, KINDS, OptionsRow, POPUP_SUMMARIES, ShowKinds, sameOptions, type Entity, type Kind, type Options } from './entityUi'
import { countMentions, entityRows, exportSheets } from './pdfEntities'
import { ANNOTATE_LIMIT_MS, TEXT_FILE_MAX_BYTES, annotateParts, partsNote, tooBig } from './annotateRun'
import { SHEET_EXAMPLES, fetchExampleSheet } from './sheetExamples'

const MAX_FILES = 10
/** Text sent to the tagger per spreadsheet (four parts of 500,000 characters). */
const MAX_CHARS = 2_000_000
/** Rows drawn at first per sheet; more on request (every row is annotated). */
const VIEW_ROWS = 500
const MAX_COLS = 80

/** A cell's text split into plain parts and mentions of tagged names. */
type Part = string | { text: string; name: string }
function cellParts(text: string, names: string[]): Part[] {
  const ms = findMentions(text, names)
  if (!ms.length) return [text]
  const out: Part[] = []
  let at = 0
  for (const m of ms) { if (m.start > at) out.push(text.slice(at, m.start)); out.push({ text: text.slice(m.start, m.end), name: m.name }); at = m.end }
  if (at < text.length) out.push(text.slice(at))
  return out
}

/** The sheets with one more column naming the entities found in each row; the first row is the header. */
function annotatedSheets(sheets: ReadSheet[], units: SheetUnit[], kindsOf: Map<string, Entity[]>, shown: Set<Kind>): Sheet[] {
  const names = [...kindsOf.keys()]
  const unitAt = new Map(units.map((u) => [`${u.sheet}:${u.row}`, u]))
  return sheets.map((s, si) => {
    const width = Math.max(1, ...s.rows.map((r) => r.length))
    const head = s.rows[0] ?? []
    const used = new Set<string>()
    const cols = Array.from({ length: width }, (_, j) => {
      let c = (head[j] ?? '').trim() || columnName(j), k = 2
      while (used.has(c.toLowerCase())) c = `${(head[j] ?? '').trim() || columnName(j)} (${k++})`
      used.add(c.toLowerCase()); return c
    })
    const extra = 'Entities found (Flame, EXTRACT)'
    const rowsOut = s.rows.slice(1).map((r, i) => {
      const o: Record<string, unknown> = {}
      cols.forEach((c, j) => { const v = r[j] ?? ''; o[c] = v !== '' && /^-?\d+(\.\d+)?(e[+-]?\d+)?$/i.test(v) ? Number(v) : v })
      const u = unitAt.get(`${si}:${i + 2}`)
      if (u) {
        const found = new Map<string, string>()
        for (const m of findMentions(u.text, names)) for (const e of kindsOf.get(m.name) ?? []) {
          if (shown.has(e.kind)) found.set(`${e.kind} ${e.id}`, `${m.name} (${KIND[e.kind].label}: ${e.id})`)
        }
        o[extra] = [...found.values()].join('; ')
      }
      return o
    })
    return { name: s.name, rows: rowsOut, columns: [...cols, extra] }
  })
}

/**
 * One spreadsheet in its own tab: its options (organism, entity types), and two views. The
 * viewer shows the sheets as a table with every name the EXTRACT tagger recognises highlighted
 * in its cell; the entities view lists them as sortable tables per type, with their rows and other
 * IDs. Clicking a highlight or a name shows what it is. The file stays in the browser; only the
 * cells' text is sent to the tagger.
 */
function SheetDocument({ source, initial, active, onCreated, onStatus, onOptions }: {
  source: File; initial: Options; active: boolean
  onCreated: (l: AnalyteList) => void; onStatus: (s: { busy: boolean; entities: number | null; error: boolean }) => void
  onOptions: (o: Options) => void
}) {
  const [sheets, setSheets] = useState<ReadSheet[] | null>(null)
  const [entities, setEntities] = useState<Entity[] | null>(null)
  const [busy, setBusy] = useState<string | null>(null)
  const [err, setErr] = useState<unknown>(null)
  const [options, setOptionsState] = useState<Options>(initial)
  const [used, setUsed] = useState<Options>(initial)
  const [view, setView] = useState<'viewer' | 'entities'>('viewer')
  const [shown, setShown] = useState<Set<Kind>>(new Set(KINDS.map((k) => k.id)))
  const [sheetIx, setSheetIx] = useState(0)
  const [limit, setLimit] = useState(VIEW_ROWS)
  const [popup, setPopup] = useState<{ x: number; y: number; name: string } | null>(null)
  const box = useRef<HTMLDivElement>(null)
  // The running annotation: Stop (or closing the tab) cancels its requests, and only those.
  const stopRef = useRef<AbortController | null>(null)
  const [partial, setPartial] = useState<string | null>(null)
  useEffect(() => () => stopRef.current?.abort(), [])
  const setOptions = (o: Options) => { setOptionsState(o); onOptions(o) }

  const units = useMemo(() => (sheets ? sheetUnits(sheets) : []), [sheets])
  const chars = useMemo(() => units.reduce((s, u) => s + u.text.length + 1, 0), [units])
  const sheetNames = useMemo(() => (sheets ?? []).map((s) => s.name), [sheets])

  useEffect(() => {
    let cancelled = false
    setErr(null); setSheets(null); setEntities(null); setPopup(null)
    const big = tooBig(source)
    if (big) { setErr(new Error(big)); return }
    setBusy('Reading the spreadsheet')
    readSheetFile(source)
      .then((s) => { if (!cancelled) { setSheets(s); setSheetIx(Math.max(0, s.findIndex((x) => x.rows.some((r) => r.some((c) => c.trim()))))) } })
      .catch((e) => { if (!cancelled) setErr(e) })
      .finally(() => { if (!cancelled) setBusy(null) })
    return () => { cancelled = true }
  }, [source])

  const annotate = async () => {
    if (!sheets || !options.kinds.size) return
    const run = options
    const stop = new AbortController()
    stopRef.current?.abort(); stopRef.current = stop
    setBusy('Recognising entities with the EXTRACT tagger'); setErr(null); setPopup(null); setPartial(null)
    try {
      // Up to MAX_CHARS of text, in parts the tagger takes (500,000 characters each), all within the
      // 2-minute limit; same entities are merged, and a failed part does not lose the others.
      let total = 0
      const kept = units.filter((u) => (total += u.text.length + 1) <= MAX_CHARS)
      const parts = textChunks(sheetTexts(sheets, kept))
      const r = await annotateParts(parts,
        (text, signal) => api<{ entities: Entity[] }>('/inputs/textmining/annotate', { body: { text, organismTaxId: run.organism, kinds: [...run.kinds] }, signal }).then((x) => x.entities),
        (e) => `${e.kind}\u0001${e.name}\u0001${e.id}`,
        { signal: stop.signal, onPart: (i, n) => { if (n > 1) setBusy(`Recognising entities with the EXTRACT tagger (part ${i + 1} of ${n})`) } })
      if (!r.done && !r.stopped) throw r.error ?? new Error('The EXTRACT tagger did not answer. Please try again later.')
      setEntities(r.found); setUsed(run); setShown(new Set(run.kinds)); setPartial(partsNote(r, parts.length, 'spreadsheet'))
    } catch (e) { setErr(e) } finally { if (stopRef.current === stop) { stopRef.current = null; setBusy(null) } }
  }
  useEffect(() => { if (sheets && chars >= 3) annotate() // annotate as soon as a sheet with text is open
    // eslint-disable-next-line react-hooks/exhaustive-deps
  }, [sheets])

  // Tagged names → their entities (a name can be several kinds, and several IDs of one kind).
  const kindsOf = useMemo(() => {
    const m = new Map<string, Entity[]>()
    for (const e of entities ?? []) m.set(e.name, [...(m.get(e.name) ?? []), e])
    return m
  }, [entities])
  const names = useMemo(() => [...kindsOf.keys()], [kindsOf])
  const mentions = useMemo(() => (entities ? countMentions(units.map((u) => u.text), entities) : new Map<string, { count: number; pages: number[] }>()), [units, entities])
  const rows = useMemo(() => (entities ? entityRows(entities, mentions) : []), [entities, mentions])
  const countByKind = useMemo(() => {
    const c = new Map<Kind, number>()
    for (const r of rows) c.set(r.kind as Kind, (c.get(r.kind as Kind) ?? 0) + r.mentions)
    return c
  }, [rows])
  const places = (n: number[]) => rowPlaces(units, sheetNames, n)

  const onStatusRef = useRef(onStatus); onStatusRef.current = onStatus
  useEffect(() => { onStatusRef.current({ busy: !!busy, entities: entities ? rows.length : null, error: !!err }) }, [busy, entities, rows, err])

  const stem = source.name.replace(/\.(xlsx|xls|csv|tsv|txt)$/i, '')
  const kindsFound = KINDS.filter((k) => rows.some((r) => r.kind === k.id))
  const download = () => {
    if (!sheets) return
    const bytes = buildXlsx([...annotatedSheets(sheets, units, kindsOf, shown), ...exportSheets(rows, kindsFound, { placeLabel: 'Rows', places })])
    const a = document.createElement('a')
    a.href = URL.createObjectURL(new Blob([bytes as BlobPart], { type: 'application/vnd.openxmlformats-officedocument.spreadsheetml.sheet' }))
    a.download = `${stem}_annotated.xlsx`
    document.body.appendChild(a); a.click(); a.remove(); setTimeout(() => URL.revokeObjectURL(a.href), 5000)
  }

  // The kind a mention is coloured by: the first shown kind of its name (insulin: gene before chemical).
  const kindOfName = (name: string) => (kindsOf.get(name) ?? []).map((e) => e.kind).find((k) => shown.has(k))
  const sheet = sheets?.[sheetIx]
  const width = sheet ? Math.min(MAX_COLS, Math.max(1, ...sheet.rows.slice(0, limit).map((r) => r.length))) : 0
  const pick = (e: React.MouseEvent, name: string) => {
    e.stopPropagation()
    const c = box.current, t = (e.currentTarget as HTMLElement).getBoundingClientRect()
    if (!c) return
    const o = c.getBoundingClientRect()
    setPopup({ name, x: Math.max(0, Math.min(t.left - o.left + c.scrollLeft, c.scrollWidth - 390)), y: t.bottom - o.top + c.scrollTop })
  }
  const pop = popup ? kindsOf.get(popup.name) ?? [] : []
  const popRow = popup && pop[0] ? rows.find((r) => r.kind === pop[0].kind && r.id === pop[0].id) : undefined
  const changed = !sameOptions(options, used)
  const truncated = chars > MAX_CHARS
  return (
    <div className="stack-sm pdfdoc-doc" hidden={!active}>
      <OptionsRow value={options} onChange={setOptions} what="spreadsheet" action={(
        <button className={`btn btn-sm ${changed && entities ? 'btn-secondary' : 'btn-ghost'}`} disabled={!options.kinds.size || !sheets || !!busy} onClick={annotate}
          title={changed ? 'Annotate this spreadsheet with the organism and types chosen now' : 'Annotate this spreadsheet again'}>Annotate again</button>
      )} />
      {busy && (
        <div className="row annotate-busy">
          <BusyBar label={busy} expect={busy.startsWith('Recognising') ? Math.min(ANNOTATE_LIMIT_MS / 1000, 6 + Math.min(chars, MAX_CHARS) / 8000) : 4} />
          {busy.startsWith('Recognising') && <button className="btn btn-ghost btn-sm" onClick={() => stopRef.current?.abort()}
            title="Stop annotating this spreadsheet (the entities found so far are kept)">Stop</button>}
        </div>
      )}
      <ErrorNote error={err} />
      {partial && <Note kind="warning">{partial}</Note>}
      {sheets && chars < 3 && <Note kind="warning">This file has no text in its cells, so there is nothing to annotate.</Note>}
      {truncated && entities && <Note kind="warning">This spreadsheet has {chars.toLocaleString('en-US')} characters of text; only the rows in the first {MAX_CHARS.toLocaleString('en-US')} were annotated. Split the file to annotate the rest.</Note>}
      {entities?.length === 0 && !busy && !err && !partial && <Note kind="warning">The EXTRACT tagger found no entities. If the cells should have some, the tagger may not have answered. Press Annotate again to retry.</Note>}
      {entities && changed && <Note kind="info">The organism or entity types have changed since this spreadsheet was annotated: press <em>Annotate again</em> to use them.</Note>}
      {sheets && (
        <div className="row wrap pdfdoc-bar">
          <Segmented label="View" value={view} onChange={(v) => { setView(v); setPopup(null) }}
            options={[{ value: 'viewer', label: 'Viewer' }, { value: 'entities', label: entities ? `Entities (${rows.length.toLocaleString()})` : 'Entities' }]} />
          <span className="small"><strong>{source.name}</strong> · {sheets.length} sheet{sheets.length === 1 ? '' : 's'} · {units.length.toLocaleString()} rows with text{entities ? ` · ${rows.length.toLocaleString()} entities` : ''}</span>
          <span className="toolbar-spacer" />
          {view === 'viewer' && <button className="btn btn-primary btn-sm" disabled={!!busy || !entities} onClick={download}
            title="The sheets with a column naming the entities found in each row (of the types highlighted), and the entity tables">Download annotated Excel</button>}
        </div>
      )}

      <div className="stack-sm pdfdoc-viewer" hidden={view !== 'viewer'}>
        {entities && <ShowKinds kinds={used.kinds} shown={shown} counts={countByKind} onChange={setShown} />}
        {sheets && sheets.length > 1 && (
          <div className="sheetdoc-sheets" role="tablist" aria-label="Sheets">
            {sheets.map((s, i) => (
              <button key={i} role="tab" aria-selected={i === sheetIx} className={i === sheetIx ? 'active' : ''} onClick={() => { setSheetIx(i); setLimit(VIEW_ROWS); setPopup(null) }}>{s.name}</button>
            ))}
          </div>
        )}
        {sheet && active && (
          <div className="sheetdoc-grid" ref={box} onClick={(e) => { if (!(e.target as Element).closest('.sheetdoc-hl, .pdfdoc-pop')) setPopup(null) }}>
            <table>
              <thead><tr><th className="sheetdoc-corner" />{Array.from({ length: width }, (_, j) => <th key={j}>{columnName(j)}</th>)}</tr></thead>
              <tbody>
                {sheet.rows.slice(0, limit).map((r, i) => (
                  <tr key={i}>
                    <th>{i + 1}</th>
                    {Array.from({ length: width }, (_, j) => {
                      const text = r[j] ?? ''
                      return (
                        <td key={j}>{text && entities ? cellParts(text, names).map((p, k) => {
                          if (typeof p === 'string') return p
                          const kind = kindOfName(p.name)
                          if (!kind) return p.text
                          return <mark key={k} className="sheetdoc-hl" style={{ ['--hl' as string]: KIND[kind].color }} title={`${p.name} — ${(kindsOf.get(p.name) ?? []).map((e) => KIND[e.kind].label).filter((v, x, a) => a.indexOf(v) === x).join(', ')}`}
                            onClick={(e) => pick(e, p.name)}>{p.text}</mark>
                        }) : text}</td>
                      )
                    })}
                  </tr>
                ))}
              </tbody>
            </table>
            {popup && (
              <div className="pdfdoc-pop" style={{ left: popup.x, top: popup.y + 4 }} role="group" aria-label="Entity">
                <button className="pdfdoc-pop-x" aria-label="Close" onClick={() => setPopup(null)}>×</button>
                <strong>{popup.name}</strong> <span className="muted small">{[...new Set(pop.map((e) => KIND[e.kind].label))].join(', ')}</span>
                {pop.length > 1 && <div className="small muted">{pop.length} entries share this name{pop.length > POPUP_SUMMARIES ? ` (summaries of the first ${POPUP_SUMMARIES}; all are in the Entities view)` : ''}</div>}
                {pop.map((e, j) => (
                  <div key={`${e.kind}-${e.id}`} className="pdfdoc-pop-entry">
                    <div className="small">{isHttpUrl(e.url) ? <a href={e.url} target="_blank" rel="noopener noreferrer">{e.id} ↗</a> : e.id}</div>
                    {j < POPUP_SUMMARIES && <EntitySummary kind={e.kind} id={e.id} />}
                  </div>
                ))}
                {popRow && <div className="small muted">{popRow.mentions} mention{popRow.mentions === 1 ? '' : 's'} ({sheetNames.length > 1 ? 'rows by sheet, ' : 'rows '}{places(popRow.pages)})</div>}
              </div>
            )}
          </div>
        )}
        {sheet && (sheet.rows.length > limit || sheet.rows.some((r) => r.length > MAX_COLS)) && (
          <div className="row small muted">
            {sheet.rows.length > limit && <>Showing rows 1–{limit.toLocaleString()} of {sheet.rows.length.toLocaleString()} (all rows are annotated and in the Entities view).
              <button className="btn btn-ghost btn-sm" onClick={() => setLimit((l) => l + 2000)}>Show more rows</button></>}
            {sheet.rows.some((r) => r.length > MAX_COLS) && <span>Only the first {MAX_COLS} columns are drawn.</span>}
          </div>
        )}
        {sheet && !sheet.rows.length && <p className="muted small">This sheet is empty.</p>}
      </div>

      <div className="stack-sm pdfdoc-entities" hidden={view !== 'entities'}>
        {!entities && <p className="muted small">{busy ? 'The entities appear here when the tagger has answered.' : 'No entities yet.'}</p>}
        {entities && rows.length > 0 && (
          <EntityTables rows={rows} entities={entities} organism={used.organism} organismNow={options.organism} stem={stem}
            placeLabel="Rows" places={places}
            intro={`Click a name to see what it is. Mentions are counted in the cells; Rows are as numbered in the file${sheets && sheets.length > 1 ? ', by sheet' : ''}. The tables sort by any column.`}
            saveMeta={{ method: 'textmining-sheet', source: source.name }} onCreated={onCreated} />
        )}
      </div>
    </div>
  )
}

interface Doc { id: string; file: File; initial: Options }

/** Annotate spreadsheets (Excel .xlsx / .xls, CSV, TSV) with EXTRACT, one tab per file, like PDF documents. */
export function SheetAnnotate({ onCreated }: { onCreated: (l: AnalyteList) => void }) {
  const [defaults, setDefaults] = useState<Options>(DEFAULT_OPTIONS)
  const [docs, setDocs] = useState<Doc[]>([])
  const [active, setActive] = useState<string | null>(null)
  const [status, setStatus] = useState<Record<string, { busy: boolean; entities: number | null; error: boolean }>>({})
  const [note, setNote] = useState<string | null>(null)
  const [example, setExample] = useState<{ loading: boolean; error: unknown }>({ loading: false, error: null })
  const add = (files: File[]) => {
    if (!files.length) return
    // The size is checked first: a file over the limit is not read at all.
    const big = files.map((f) => tooBig(f)).filter((m): m is string => !!m)
    const typed = files.filter((f) => /\.(xlsx|xls|csv|tsv|txt)$/i.test(f.name))
    const ok = typed.filter((f) => !tooBig(f))
    const room = MAX_FILES - docs.length
    const taken = ok.slice(0, Math.max(0, room)).map((file, i) => ({ id: `${Date.now()}-${i}-${file.name}`, file, initial: defaults }))
    const notes = [
      ...big,
      typed.length < files.length ? 'Only Excel (.xlsx, .xls), CSV, TSV and text files can be annotated here; the others were skipped.' : '',
      ok.length > room ? `At most ${MAX_FILES} files at a time; ${ok.length - Math.max(0, room)} of ${ok.length} were not opened.` : '',
    ].filter(Boolean)
    setNote(notes.length ? notes.join(' ') : null)
    if (!taken.length) return
    setDocs((d) => [...d, ...taken])
    setActive(taken[0].id)
  }
  const loadExamples = async () => {
    const todo = SHEET_EXAMPLES.filter((e) => !docs.some((d) => d.file.name === e.name))
    if (!todo.length) { setActive(docs.find((d) => d.file.name === SHEET_EXAMPLES[0].name)?.id ?? active); return }
    setExample({ loading: true, error: null })
    try { add(await Promise.all(todo.map((e) => fetchExampleSheet(e)))); setExample({ loading: false, error: null }) }
    catch (e) { setExample({ loading: false, error: e }) }
  }
  const openExamples = SHEET_EXAMPLES.filter((e) => docs.some((d) => d.file.name === e.name))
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
          {docs.length ? 'Add files' : 'Choose files'}
          <input type="file" multiple accept={SHEET_FILE_ACCEPT} aria-label="Spreadsheet files" disabled={docs.length >= MAX_FILES}
            onChange={(e) => { add(Array.from(e.target.files ?? [])); e.target.value = '' }} />
        </label>
        <button className="btn btn-ghost btn-sm" onClick={loadExamples} disabled={example.loading || docs.length >= MAX_FILES}
          title="Open two example files: an Excel workbook of cancer drug targets and a CSV of TP53 interactors">Load example spreadsheets</button>
        {docs.length > 0 && <span className="small muted">{docs.length} of up to {MAX_FILES} files open; each has its own options, viewer and entity tables.</span>}
      </div>
      {!docs.length && (<>
        <OptionsRow value={defaults} onChange={setDefaults} what="spreadsheet" />
        <p className="muted small">Choose one or more Excel (.xlsx, .xls), CSV or TSV files (up to {MAX_FILES}), or <em>Load example spreadsheets</em>; each opens in its own tab, annotated with the organism and types above (you can change them per file). The <em>Viewer</em> shows every sheet as a table with each recognised name highlighted in its cell; <em>Entities</em> lists them in sortable tables with the rows they are in and their other IDs, to filter and export. Click a highlight or a name for a summary of what it is. The files stay in your browser: only the cells' text is sent to the EXTRACT tagger (JensenLab). Up to {TEXT_FILE_MAX_BYTES / 1024 / 1024} MB per file; annotating one file may take at most {ANNOTATE_LIMIT_MS / 60000} minutes (then it stops and keeps what was found).</p>
      </>)}
      {note && <Note kind="info">{note}</Note>}
      {example.loading && <BusyBar label="Loading the example spreadsheets" expect={3} />}
      <ErrorNote error={example.error} />
      {openExamples.length > 0 && (
        <p className="example-source"><strong>Example data</strong> (made for Flame):{' '}
          {openExamples.map((e, i) => <span key={e.path}>{i > 0 && '; '}<em>{e.name}</em>: {e.about}</span>)}.
        </p>
      )}
      {docs.length > 0 && (
        <div className="pdfdoc-tabs" role="tablist" aria-label="Spreadsheets">
          {docs.map((d) => {
            const st = status[d.id]
            return (
              <span key={d.id} className={`pdfdoc-tab${d.id === active ? ' active' : ''}`}>
                <button role="tab" aria-selected={d.id === active} title={d.file.name} onClick={() => setActive(d.id)}>
                  <span className="pdfdoc-tab-name">{d.file.name}</span>
                  <span className="muted small">{st?.busy ? ' …' : st?.error ? ' !' : st?.entities != null ? ` ${st.entities}` : ''}</span>
                </button>
                <button className="pdfdoc-tab-x" aria-label={`Close ${d.file.name}`} onClick={() => close(d.id)}>×</button>
              </span>
            )
          })}
        </div>
      )}
      {docs.map((d) => (
        <SheetDocument key={d.id} source={d.file} initial={d.initial} active={d.id === active} onCreated={onCreated} onOptions={setDefaults}
          onStatus={(st) => setStatus((s) => (s[d.id]?.busy === st.busy && s[d.id]?.entities === st.entities && s[d.id]?.error === st.error ? s : { ...s, [d.id]: st }))} />
      ))}
    </div>
  )
}

