/**
 * The entities of an annotated PDF or spreadsheet as tables: one row per database entry (kind + ID), with the
 * names it was found under, its mentions and the pages they are on. Mentions are counted on each
 * page's text (as the viewer highlights them), so the tables do not need the viewer on screen.
 */
import { findMentions } from '../../lib/pdfText'
import type { Sheet } from '../../lib/xlsx'

export interface TaggedEntity { name: string; kind: string; id: string; url: string }
export interface EntityRow {
  kind: string; id: string; url: string
  names: string[]
  mentions: number
  pages: number[]
  /** Every name of this entry also names another entry of the same kind (no name picks it out alone). */
  ambiguous: boolean
}
export type EntitySortKey = 'name' | 'id' | 'mentions' | 'page'

const key = (kind: string, name: string) => `${kind}\u0001${name}`

/** Mentions of every tagged name, per page (1-based): kind + name → { count, pages }. */
export function countMentions(pageTexts: string[], entities: TaggedEntity[]): Map<string, { count: number; pages: number[] }> {
  const kindsOf = new Map<string, Set<string>>()
  for (const e of entities) kindsOf.set(e.name, (kindsOf.get(e.name) ?? new Set()).add(e.kind))
  const out = new Map<string, { count: number; pages: number[] }>()
  pageTexts.forEach((text, i) => {
    for (const m of findMentions(text, [...kindsOf.keys()])) {
      // A name tagged as several kinds (insulin: gene and chemical) is a mention of each.
      for (const kind of kindsOf.get(m.name) ?? []) {
        const r = out.get(key(kind, m.name)) ?? { count: 0, pages: [] }
        r.count++
        if (r.pages[r.pages.length - 1] !== i + 1) r.pages.push(i + 1)
        out.set(key(kind, m.name), r)
      }
    }
  })
  return out
}

/**
 * Mentions per kind, from countMentions' map (keys are kind + name, so each mention counts once even
 * when its name has several IDs; summing the per-ID rows would count it once per ID).
 */
export function mentionsByKind(mentions: Map<string, { count: number }>): Map<string, number> {
  const out = new Map<string, number>()
  for (const [k, m] of mentions) { const kind = k.slice(0, k.indexOf('\u0001')); out.set(kind, (out.get(kind) ?? 0) + m.count) }
  return out
}

/** One row per kind + ID, in the order the tagger found them. */
export function entityRows(entities: TaggedEntity[], mentions: Map<string, { count: number; pages: number[] }>): EntityRow[] {
  const idsOfName = new Map<string, Set<string>>()
  for (const e of entities) idsOfName.set(key(e.kind, e.name), (idsOfName.get(key(e.kind, e.name)) ?? new Set()).add(e.id))
  const rows = new Map<string, EntityRow>()
  for (const e of entities) {
    const k = key(e.kind, e.id)
    const r = rows.get(k) ?? { kind: e.kind, id: e.id, url: e.url, names: [], mentions: 0, pages: [], ambiguous: false }
    if (!r.names.includes(e.name)) {
      r.names.push(e.name)
      const m = mentions.get(key(e.kind, e.name))
      if (m) { r.mentions += m.count; r.pages = [...new Set([...r.pages, ...m.pages])].sort((a, b) => a - b) }
    }
    rows.set(k, r)
  }
  for (const r of rows.values()) r.ambiguous = r.names.every((n) => (idsOfName.get(key(r.kind, n))?.size ?? 0) > 1)
  return [...rows.values()]
}

export function sortRows(rows: EntityRow[], by: EntitySortKey, dir: 1 | -1): EntityRow[] {
  const v = (r: EntityRow): number | string => by === 'name' ? r.names[0].toLowerCase() : by === 'id' ? r.id : by === 'mentions' ? r.mentions : (r.pages[0] ?? Infinity)
  return [...rows].sort((a, b) => {
    const x = v(a), y = v(b)
    return (x < y ? -1 : x > y ? 1 : a.names[0].localeCompare(b.names[0])) * dir
  })
}

/** Pages as a short list: 1–3, 7, 9–10. */
export function pageRanges(pages: number[]): string {
  const out: string[] = []
  for (let i = 0; i < pages.length; i++) {
    let j = i
    while (j + 1 < pages.length && pages[j + 1] === pages[j] + 1) j++
    out.push(j > i ? `${pages[i]}–${pages[j]}` : `${pages[i]}`)
    i = j
  }
  return out.join(', ')
}

/** Another identifier of an entity (NCBI Gene, UniProt, ChEBI, ...), from /inputs/textmining/xrefs. */
export interface Xref { db: string; id: string; url: string }
/** Other IDs by kind + ID (xrefKey). */
export type XrefMap = Map<string, Xref[]>
export const xrefKey = (kind: string, id: string) => key(kind, id)

/**
 * How the exports describe where an entity is (PDF: pages; spreadsheet: sheets and rows) and the
 * other IDs to add as columns (one column per database, in the order they first appear).
 */
export interface ExportOptions { placeLabel?: string; places?: (units: number[]) => string; xrefs?: XrefMap }

export const EXPORT_COLUMNS = ['Name', 'Type', 'ID', 'Mentions', 'Pages', 'Ambiguous', 'Link']

/** The databases of the other IDs, in order of first appearance. */
export function xrefColumns(rows: EntityRow[], xrefs?: XrefMap): string[] {
  const out: string[] = []
  if (!xrefs) return out
  for (const r of rows) for (const x of xrefs.get(xrefKey(r.kind, r.id)) ?? []) if (!out.includes(x.db)) out.push(x.db)
  return out
}

/** The export's columns: the PDF default, or with the place label and other-ID columns. */
export function exportColumns(rows: EntityRow[], opt: ExportOptions = {}): string[] {
  if (!opt.placeLabel && !opt.xrefs) return EXPORT_COLUMNS
  return ['Name', 'Type', 'ID', ...xrefColumns(rows, opt.xrefs), 'Mentions', opt.placeLabel ?? 'Pages', 'Ambiguous', 'Link']
}

function exportRow(r: EntityRow, label: string, opt: ExportOptions) {
  const other: Record<string, string> = {}
  for (const x of opt.xrefs?.get(xrefKey(r.kind, r.id)) ?? []) other[x.db] = other[x.db] ? `${other[x.db]}; ${x.id}` : x.id
  return {
    Name: r.names.join('; '), Type: label, ID: r.id, ...other, Mentions: r.mentions, [opt.placeLabel ?? 'Pages']: (opt.places ?? pageRanges)(r.pages),
    Ambiguous: r.ambiguous ? 'yes' : '', Link: r.url,
  }
}

/** Rows for the CSV export (all kinds, most mentioned first within each kind). */
export function exportRows(rows: EntityRow[], kinds: { id: string; label: string }[], opt: ExportOptions = {}) {
  return kinds.flatMap((k) => sortRows(rows.filter((r) => r.kind === k.id), 'mentions', -1).map((r) => exportRow(r, k.label, opt)))
}

/** Excel export: every entity on the first sheet, then one sheet per kind that has entities. */
export function exportSheets(rows: EntityRow[], kinds: { id: string; label: string }[], opt: ExportOptions = {}): Sheet[] {
  const all = exportRows(rows, kinds, opt)
  const columns = exportColumns(rows, opt)
  const other = xrefColumns(rows, opt.xrefs)
  // A kind's sheet has only the other-ID columns its entities have (genes: NCBI Gene...; chemicals: ChEBI...).
  const colsOf = (label: string) => (other.length
    ? columns.filter((c) => !other.includes(c) || all.some((r) => r.Type === label && (r as Record<string, unknown>)[c]))
    : columns)
  return [
    { name: 'All entities', rows: all, columns },
    ...kinds.filter((k) => rows.some((r) => r.kind === k.id))
      .map((k) => ({ name: k.label, rows: all.filter((r) => r.Type === k.label), columns: colsOf(k.label) })),
  ]
}
