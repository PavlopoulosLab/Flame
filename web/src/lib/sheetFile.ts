import { SAVE_AS_CSV, decodeText } from './textFile'

/**
 * CSV files for "From text" → CSV table, read into a sheet of cells (Excel workbooks are not
 * read: save them as CSV). Row numbers stay as in the file (an empty row is kept empty), so the
 * viewer and the exports can point to "row 12" as a spreadsheet shows it.
 */
export interface ReadSheet {
  name: string; rows: string[][]
  /** The file was not UTF-8 and was read as Windows-1252 (say so: see legacyNote). */
  legacy?: boolean
}
export const SHEET_FILE_ACCEPT = '.csv'

const isZip = (b: Uint8Array) => b[0] === 0x50 && b[1] === 0x4b
const isOle = (b: Uint8Array) => [0xd0, 0xcf, 0x11, 0xe0].every((x, i) => b[i] === x)

/**
 * CSV / TSV text as rows of cells: quoted cells may hold the separator, quotes ("") and line breaks.
 * A quoted cell may follow spaces after the separator (a, "b,c"), and spaces between its closing
 * quote and the next separator are dropped, as many tools write ", " between cells.
 */
export function parseDelimited(text: string, delim: string): string[][] {
  const rows: string[][] = []
  // closed: a quoted cell has just ended; pad: spaces after it, dropped if the separator comes next
  let row: string[] = [], cell = '', q = false, closed = false, pad = ''
  const t = text.replace(/^﻿/, '')
  for (let i = 0; i < t.length; i++) {
    const ch = t[i]
    if (q) {
      if (ch === '"' && t[i + 1] === '"') { cell += '"'; i++ }
      else if (ch === '"') { q = false; closed = true }
      else cell += ch
    } else if (ch === '"' && !closed && cell.trim() === '') { q = true; cell = '' }
    else if (ch === delim) { row.push(cell); cell = ''; closed = false; pad = '' }
    else if (ch === '\n' || ch === '\r') {
      if (ch === '\r' && t[i + 1] === '\n') i++
      row.push(cell); rows.push(row); row = []; cell = ''; closed = false; pad = ''
    } else if (closed && (ch === ' ' || ch === '\t')) pad += ch
    else { cell += pad + ch; pad = ''; closed = false }
  }
  if (cell !== '' || row.length) { row.push(cell); rows.push(row) }
  return rows.map((r) => (r.length === 1 && r[0] === '' ? [] : r))
}

/** The separator of delimited text: tab, semicolon or comma, whichever splits the first lines most evenly. */
export function guessDelimiter(text: string, name = ''): string {
  if (/\.tsv$/i.test(name)) return '\t'
  const lines = text.split(/\r?\n/).filter((l) => l.trim()).slice(0, 30)
  let best = ',', score = 0
  for (const d of ['\t', ';', ',']) {
    const counts = lines.map((l) => l.split(d).length - 1)
    const min = Math.min(...counts)
    // every line has the separator: the more per line, the likelier it is the one
    const s = min > 0 ? min + (d === '\t' ? 0.5 : 0) : 0
    if (s > score) { best = d; score = s }
  }
  return best
}

/** The cells of a CSV file (comma, semicolon or tab separated). An Excel workbook renamed to .csv is refused by its content. */
export function readSheetBytes(bytes: Uint8Array, name = ''): ReadSheet[] {
  if (isZip(bytes) || isOle(bytes)) throw new Error(`${name || 'This file'} is an Excel workbook. ${SAVE_AS_CSV}`)
  const { text, legacy } = decodeText(bytes)
  if (text.slice(0, 2000).includes('\u0000')) throw new Error(`${name || 'This file'} is not a CSV text file.`)
  const sheet: ReadSheet = { name: name.replace(/\.csv$/i, '') || 'Sheet1', rows: parseDelimited(text, guessDelimiter(text, name)) }
  return [legacy ? { ...sheet, legacy } : sheet]
}

export async function readSheetFile(file: File): Promise<ReadSheet[]> {
  return readSheetBytes(new Uint8Array(await file.arrayBuffer()), file.name)
}

/** One row of a sheet with text: its sheet (index), row number (1-based, as in Excel) and text. */
export interface SheetUnit { sheet: number; row: number; text: string }

/** The cells of a row as one line for the tagger: " | " between cells keeps names in separate cells apart. */
export const rowText = (cells: string[]) => cells.map((c) => c.trim()).filter(Boolean).join(' | ')

export function sheetUnits(sheets: ReadSheet[]): SheetUnit[] {
  return sheets.flatMap((s, si) => s.rows.map((r, ri) => ({ sheet: si, row: ri + 1, text: rowText(r) })).filter((u) => u.text))
}

/** Text of each sheet for the tagger (one line per row). */
export const sheetTexts = (sheets: ReadSheet[], units = sheetUnits(sheets)) =>
  sheets.map((_, si) => units.filter((u) => u.sheet === si).map((u) => u.text).join('\n')).filter((t) => t.trim())

/** Where mentions are, as "2–5, 9" (one sheet) or "Targets: 2–5; Notes: 3" (several), from unit indices (1-based). */
export function rowPlaces(units: SheetUnit[], sheetNames: string[], unitNumbers: number[]): string {
  const bySheet = new Map<number, number[]>()
  for (const n of unitNumbers) {
    const u = units[n - 1]
    if (u) bySheet.set(u.sheet, [...(bySheet.get(u.sheet) ?? []), u.row])
  }
  const ranges = (rows: number[]) => {
    const r = [...new Set(rows)].sort((a, b) => a - b), out: string[] = []
    for (let i = 0; i < r.length; i++) { let j = i; while (j + 1 < r.length && r[j + 1] === r[j] + 1) j++; out.push(j > i ? `${r[i]}–${r[j]}` : `${r[i]}`); i = j }
    return out.join(', ')
  }
  const parts = [...bySheet.entries()].sort((a, b) => a[0] - b[0])
  return sheetNames.length > 1 ? parts.map(([s, rows]) => `${sheetNames[s]}: ${ranges(rows)}`).join('; ') : parts.map(([, rows]) => ranges(rows)).join('')
}

/** Excel's name of a column: 0 → A, 26 → AA. */
export const columnName = (i: number) => { let s = ''; i += 1; while (i > 0) { const m = (i - 1) % 26; s = String.fromCharCode(65 + m) + s; i = Math.floor((i - 1) / 26) } return s }
