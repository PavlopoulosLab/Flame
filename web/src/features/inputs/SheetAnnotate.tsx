import { useEffect, useMemo, useRef, useState } from 'react'
import { api, saveText } from '../../api/client'
import type { AnalyteList } from '../../api/types'
import { BusyBar, ErrorNote, Note, Segmented } from '../../components/ui'
import { csvCell, isHttpUrl } from '../../lib/format'
import { findMentions, mentionMatcher, textChunks, type Mention } from '../../lib/pdfText'
import { SHEET_FILE_ACCEPT, columnName, readSheetFile, rowPlaces, sheetTexts, sheetUnits, type ReadSheet, type SheetUnit } from '../../lib/sheetFile'
import { legacyNote, notCsv } from '../../lib/textFile'
import { DEFAULT_OPTIONS, EntitySummary, EntityTables, KIND, KINDS, OptionsRow, POPUP_SUMMARIES, ShowKinds, sameOptions, type Entity, type Kind, type Options } from './entityUi'
import { countMentions, entityRows, mentionsByKind } from './pdfEntities'
import { ANNOTATE_LIMIT_MS, TEXT_FILE_MAX_BYTES, annotateParts, partsNote, tooBig } from './annotateRun'
import { SHEET_EXAMPLES, fetchExampleSheet } from './sheetExamples'

const MAX_FILES = 10
/** Text sent to the tagger per CSV file (four parts of 500,000 characters). */
const MAX_CHARS = 2_000_000
/** Rows drawn at first per sheet; more on request (every row is annotated). */
const VIEW_ROWS = 500
const MAX_COLS = 80

/** A cell's text split into plain parts and mentions of tagged names. */
type Part = string | { text: string; name: string }
function cellParts(text: string, mentions: (text: string) => Mention[]): Part[] {
  const ms = mentions(text)
  if (!ms.length) return [text]
  const out: Part[] = []
  let at = 0
  for (const m of ms) { if (m.start > at) out.push(text.slice(at, m.start)); out.push({ text: text.slice(m.start, m.end), name: m.name }); at = m.end }
  if (at < text.length) out.push(text.slice(at))
  return out
}

/** The highlighted parts of every drawn cell (null for an empty cell), computed once per sheet, range and names. */
export function gridParts(rows: string[][], width: number, mentions: (text: string) => Mention[]): (Part[] | null)[][] {
  return rows.map((r) => Array.from({ length: width }, (_, j) => (r[j] ? cellParts(r[j], mentions) : null)))
}

/** A plain number ("-1.50", "007", "1e3") as the file has it: it needs no formula guard, so it is written as is. */
const PLAIN_NUMBER = /^-?\d+(\.\d+)?(e[+-]?\d+)?$/i
const tableCell = (v: string) => (PLAIN_NUMBER.test(v) ? v : csvCell(v))

/**
 * The CSV file again, every cell exactly as read (no number conversion), with one more column naming
 * the entities found in each row; the first row is the header. Text a spreadsheet would run as a
 * formula (=, +, -, @ first) gets the usual leading apostrophe; plain numbers are left alone.
 */
export function annotatedCsv(sheet: ReadSheet, sheetIndex: number, units: SheetUnit[], kindsOf: Map<string, Entity[]>, shown: Set<Kind>): string {
  const names = [...kindsOf.keys()]
  const unitAt = new Map(units.map((u) => [`${u.sheet}:${u.row}`, u]))
  const width = Math.max(1, ...sheet.rows.map((r) => r.length))
  const line = (cells: string[], extra: string) => [...Array.from({ length: width }, (_, j) => tableCell(cells[j] ?? '')), csvCell(extra)].join(',')
  const out = [line(sheet.rows[0] ?? [], 'Entities found (Flame, EXTRACT)')]
  sheet.rows.slice(1).forEach((r, i) => {
    const u = unitAt.get(`${sheetIndex}:${i + 2}`)
    const found = new Map<string, string>()
    if (u) for (const m of findMentions(u.text, names)) for (const e of kindsOf.get(m.name) ?? []) {
      if (shown.has(e.kind)) found.set(`${e.kind} ${e.id}`, `${m.name} (${KIND[e.kind].label}: ${e.id})`)
    }
    out.push(line(r, [...found.values()].join('; ')))
  })
  return out.join('\n') + '\n'
}

/** What to say when a file has no text the tagger can take (null when it has). */
export function nothingToAnnotate(units: SheetUnit[], parts: string[], max = MAX_CHARS): string | null {
  if (parts.length) return null
  const first = units[0]?.text.length ?? 0
  if (first + 1 > max) return `The first row of this file has ${first.toLocaleString('en-US')} characters, more than the ${max.toLocaleString('en-US')} that can be annotated, so there is nothing to annotate. Split it into several rows.`
  return 'This file has too little text in its cells (at least 3 letters are needed), so there is nothing to annotate.'
}

/**
 * One CSV file in its own tab: its options (organism, entity types), and two views. The
 * viewer shows the file as a table with every name the EXTRACT tagger recognises highlighted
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
  const [limit, setLimit] = useState(VIEW_ROWS)
  const [popup, setPopup] = useState<{ x: number; y: number; name: string } | null>(null)
  const box = useRef<HTMLDivElement>(null)
  // The running annotation: Stop (or closing the tab) makes Flame stop waiting for its requests, and only
  // those. The server does not notice: its tagger job ends by its own 2-minute timeout (see annotateRun.ts).
  const stopRef = useRef<AbortController | null>(null)
  const [partial, setPartial] = useState<string | null>(null)
  useEffect(() => () => stopRef.current?.abort(), [])
  const setOptions = (o: Options) => { setOptionsState(o); onOptions(o) }

  const units = useMemo(() => (sheets ? sheetUnits(sheets) : []), [sheets])
  const chars = useMemo(() => units.reduce((s, u) => s + u.text.length + 1, 0), [units])
  const sheetNames = useMemo(() => (sheets ?? []).map((s) => s.name), [sheets])
  // Up to MAX_CHARS of text, in parts the tagger takes (500,000 characters each). No parts: nothing to send.
  const parts = useMemo(() => {
    if (!sheets) return []
    let total = 0
    return textChunks(sheetTexts(sheets, units.filter((u) => (total += u.text.length + 1) <= MAX_CHARS)))
  }, [sheets, units])
  const nothing = sheets ? nothingToAnnotate(units, parts) : null

  useEffect(() => {
    let cancelled = false
    setErr(null); setSheets(null); setEntities(null); setPopup(null)
    const big = tooBig(source)
    if (big) { setErr(new Error(big)); return }
    setBusy('Reading the CSV file')
    readSheetFile(source)
      .then((s) => { if (!cancelled) setSheets(s) })
      .catch((e) => { if (!cancelled) setErr(e) })
      .finally(() => { if (!cancelled) setBusy(null) })
    return () => { cancelled = true }
  }, [source])

  const annotate = async () => {
    if (!sheets || !options.kinds.size || !parts.length) return
    const run = options
    const stop = new AbortController()
    stopRef.current?.abort(); stopRef.current = stop
    setBusy('Recognising entities with the EXTRACT tagger'); setErr(null); setPopup(null); setPartial(null)
    try {
      // All parts within the 2-minute limit; same entities are merged, and a failed part does not lose the others.
      const r = await annotateParts(parts,
        (text, signal) => api<{ entities: Entity[] }>('/inputs/textmining/annotate', { body: { text, organismTaxId: run.organism, kinds: [...run.kinds] }, signal }).then((x) => x.entities),
        (e) => `${e.kind}\u0001${e.name}\u0001${e.id}`,
        { signal: stop.signal, onPart: (i, n) => { if (n > 1) setBusy(`Recognising entities with the EXTRACT tagger (part ${i + 1} of ${n})`) } })
      if (!r.done && !r.stopped) throw r.error ?? new Error('The EXTRACT tagger did not answer. Please try again later.')
      setEntities(r.found); setUsed(run); setShown(new Set(run.kinds)); setPartial(partsNote(r, parts.length, 'file'))
    } catch (e) { setErr(e) } finally { if (stopRef.current === stop) { stopRef.current = null; setBusy(null) } }
  }
  useEffect(() => { if (sheets && parts.length) annotate() // annotate as soon as a sheet with text is open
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
  const countByKind = useMemo(() => mentionsByKind(mentions) as Map<Kind, number>, [mentions])
  const places = (n: number[]) => rowPlaces(units, sheetNames, n)
  // One regular expression for every tagged name, and the drawn cells' highlights, computed again only when
  // the names, the sheet or the drawn rows change (not on a click, a chip or a parent's status update).
  const matcher = useMemo(() => mentionMatcher(names), [names])

  const onStatusRef = useRef(onStatus); onStatusRef.current = onStatus
  useEffect(() => { onStatusRef.current({ busy: !!busy, entities: entities ? rows.length : null, error: !!err }) }, [busy, entities, rows, err])

  const stem = source.name.replace(/\.csv$/i, '')
  const download = () => {
    if (!sheets?.[0]) return
    // The table as read, with one more column naming the entities found in each row.
    saveText(annotatedCsv(sheets[0], 0, units, kindsOf, shown), `${stem}_annotated.csv`, 'text/csv')
  }

  // The kind a mention is coloured by: the first shown kind of its name (insulin: gene before chemical).
  const kindOfName = (name: string) => (kindsOf.get(name) ?? []).map((e) => e.kind).find((k) => shown.has(k))
  const sheet = sheets?.[0]
  const width = sheet ? Math.min(MAX_COLS, Math.max(1, ...sheet.rows.slice(0, limit).map((r) => r.length))) : 0
  const grid = useMemo(() => (sheet && entities ? gridParts(sheet.rows.slice(0, limit), width, matcher) : null), [sheet, entities, limit, width, matcher])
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
      <OptionsRow value={options} onChange={setOptions} what="CSV file" action={(
        <button className={`btn btn-sm ${changed && entities ? 'btn-secondary' : 'btn-ghost'}`} disabled={!options.kinds.size || !sheets || !parts.length || !!busy} onClick={annotate}
          title={changed ? 'Annotate this file with the organism and types chosen now' : 'Annotate this file again'}>Annotate again</button>
      )} />
      {busy && (
        <div className="row annotate-busy">
          <BusyBar label={busy} expect={busy.startsWith('Recognising') ? Math.min(ANNOTATE_LIMIT_MS / 1000, 6 + Math.min(chars, MAX_CHARS) / 8000) : 4} />
          {busy.startsWith('Recognising') && <button className="btn btn-ghost btn-sm" onClick={() => stopRef.current?.abort()}
            title="Stop waiting for the tagger on this file (the entities found so far are kept)">Stop</button>}
        </div>
      )}
      <ErrorNote error={err} />
      {partial && <Note kind="warning">{partial}</Note>}
      {sheet?.legacy && <Note kind="info">{legacyNote(source.name)}</Note>}
      {nothing && <Note kind="warning">{nothing}</Note>}
      {truncated && entities && <Note kind="warning">This file has {chars.toLocaleString('en-US')} characters of text; only the rows in the first {MAX_CHARS.toLocaleString('en-US')} were annotated. Split the file to annotate the rest.</Note>}
      {entities?.length === 0 && !busy && !err && !partial && <Note kind="warning">The EXTRACT tagger found no entities. If the cells should have some, the tagger may not have answered. Press Annotate again to retry.</Note>}
      {entities && changed && <Note kind="info">The organism or entity types have changed since this file was annotated: press <em>Annotate again</em> to use them.</Note>}
      {sheets && (
        <div className="row wrap pdfdoc-bar">
          <Segmented label="View" value={view} onChange={(v) => { setView(v); setPopup(null) }}
            options={[{ value: 'viewer', label: 'Viewer' }, { value: 'entities', label: entities ? `Entities (${rows.length.toLocaleString()})` : 'Entities' }]} />
          <span className="small"><strong>{source.name}</strong> · {units.length.toLocaleString()} rows with text{entities ? ` · ${rows.length.toLocaleString()} entities` : ''}</span>
          <span className="toolbar-spacer" />
          {view === 'viewer' && <button className="btn btn-primary btn-sm" disabled={!!busy || !entities} onClick={download}
            title="The table with one more column naming the entities found in each row (of the types highlighted)">Download annotated CSV</button>}
        </div>
      )}

      <div className="stack-sm pdfdoc-viewer" hidden={view !== 'viewer'}>
        {entities && <ShowKinds kinds={used.kinds} shown={shown} counts={countByKind} onChange={setShown} />}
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
                      const cell = grid?.[i]?.[j]
                      return (
                        <td key={j}>{cell ? cell.map((p, k) => {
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
        {sheet && !sheet.rows.length && <p className="muted small">This file is empty.</p>}
      </div>

      <div className="stack-sm pdfdoc-entities" hidden={view !== 'entities'}>
        {!entities && <p className="muted small">{busy ? 'The entities appear here when the tagger has answered.' : 'No entities yet.'}</p>}
        {entities && rows.length > 0 && (
          <EntityTables rows={rows} entities={entities} organism={used.organism} organismNow={options.organism} stem={stem}
            placeLabel="Rows" places={places}
            intro={`Click a name to see what it is. Mentions are counted in the cells; Rows are as numbered in the file. The tables sort by any column.`}
            saveMeta={{ method: 'textmining-sheet', source: source.name }} onCreated={onCreated} />
        )}
      </div>
    </div>
  )
}

interface Doc { id: string; file: File; initial: Options }

/** Annotate CSV files with EXTRACT, one tab per file, like PDF documents (Excel workbooks are not read: save them as CSV). */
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
    const typed = files.filter((f) => !notCsv(f.name))
    const ok = typed.filter((f) => !tooBig(f))
    const room = MAX_FILES - docs.length
    const taken = ok.slice(0, Math.max(0, room)).map((file, i) => ({ id: `${Date.now()}-${i}-${file.name}`, file, initial: defaults }))
    const notes = [
      ...big,
      typed.length < files.length ? `Only CSV files can be annotated here; ${files.filter((f) => notCsv(f.name)).map((f) => f.name).join(', ')} ${files.length - typed.length === 1 ? 'was' : 'were'} skipped${files.some((f) => /\.xlsx?$/i.test(f.name)) ? ' (save an Excel sheet as CSV to annotate it)' : ''}.` : '',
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
          <input type="file" multiple accept={SHEET_FILE_ACCEPT} aria-label="CSV files" disabled={docs.length >= MAX_FILES}
            onChange={(e) => { add(Array.from(e.target.files ?? [])); e.target.value = '' }} />
        </label>
        <button className="btn btn-ghost btn-sm" onClick={loadExamples} disabled={example.loading || docs.length >= MAX_FILES}
          title="Open two example CSV files: cancer drug targets and TP53 interactors">Load example CSV files</button>
        {docs.length > 0 && <span className="small muted">{docs.length} of up to {MAX_FILES} files open; each has its own options, viewer and entity tables.</span>}
      </div>
      {!docs.length && (<>
        <OptionsRow value={defaults} onChange={setDefaults} what="CSV file" />
        <p className="muted small">Choose one or more CSV files (up to {MAX_FILES}), or <em>Load example CSV files</em>; each opens in its own tab, annotated with the organism and types above (you can change them per file). Excel workbooks are not read: save the sheet as CSV first. The <em>Viewer</em> shows the file as a table with each recognised name highlighted in its cell; <em>Entities</em> lists them in sortable tables with the rows they are in and their other IDs, to filter and export. Click a highlight or a name for a summary of what it is. The files stay in your browser: only the cells' text is sent to the EXTRACT tagger (JensenLab). Up to {TEXT_FILE_MAX_BYTES / 1024 / 1024} MB per file; annotating one file may take at most {ANNOTATE_LIMIT_MS / 60000} minutes (then Flame stops waiting and keeps what was found).</p>
      </>)}
      {note && <Note kind="info">{note}</Note>}
      {example.loading && <BusyBar label="Loading the example CSV files" expect={3} />}
      <ErrorNote error={example.error} />
      {openExamples.length > 0 && (
        <p className="example-source"><strong>Example data</strong> (made for Flame):{' '}
          {openExamples.map((e, i) => <span key={e.path}>{i > 0 && '; '}<em>{e.name}</em>: {e.about}</span>)}.
        </p>
      )}
      {docs.length > 0 && (
        <div className="pdfdoc-tabs" role="tablist" aria-label="CSV files">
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

