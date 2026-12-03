import { strFromU8, unzipSync } from 'fflate'

/**
 * Minimal Excel (.xlsx) reader: the text of every cell, sheet by sheet in workbook order.
 * Shared strings, inline strings, numbers, booleans and the cached results of formulas are
 * read; styles, dates and formulas themselves are not. No DOM is needed (works in tests too).
 */
export interface ReadSheet { name: string; rows: string[][] }

const XLS_MAGIC = [0xd0, 0xcf, 0x11, 0xe0]
export const isOldXls = (b: Uint8Array) => XLS_MAGIC.every((x, i) => b[i] === x)
const isZip = (b: Uint8Array) => b[0] === 0x50 && b[1] === 0x4b

const decode = (s: string) => s
  .replace(/_x([0-9A-Fa-f]{4})_/g, (_, h) => String.fromCharCode(parseInt(h, 16)))   // OOXML escapes (_x000D_)
  .replace(/&#x([0-9A-Fa-f]+);/g, (_, h) => String.fromCodePoint(parseInt(h, 16)))
  .replace(/&#(\d+);/g, (_, d) => String.fromCodePoint(Number(d)))
  .replace(/&lt;/g, '<').replace(/&gt;/g, '>').replace(/&quot;/g, '"').replace(/&apos;/g, "'").replace(/&amp;/g, '&')

// Element names may carry a namespace prefix (<x:c>), written by some tools.
const P = '(?:[\\w.-]+:)?'
const attr = (tag: string, name: string) => tag.match(new RegExp(`\\s${name}="([^"]*)"`))?.[1]
/** Text of all <t> runs, without phonetic guides (<rPh>). */
const runs = (xml: string) => [...xml.replace(new RegExp(`<${P}rPh\\b[\\s\\S]*?</${P}rPh>`, 'g'), '')
  .matchAll(new RegExp(`<${P}t(?:\\s[^>]*)?>([\\s\\S]*?)</${P}t>`, 'g'))].map((m) => decode(m[1])).join('')

/** Column index of a cell reference ("C7" → 2). */
const colIndex = (ref: string) => { let n = 0; for (const ch of ref.replace(/\d+$/, '').toUpperCase()) n = n * 26 + ch.charCodeAt(0) - 64; return n - 1 }

function sheetRows(xml: string, shared: string[]): string[][] {
  const rows: string[][] = []
  const rowRe = new RegExp(`<${P}row\\b[^>]*?(?:/>|>([\\s\\S]*?)</${P}row>)`, 'g')
  const cellRe = new RegExp(`<${P}c\\b([^>]*?)(?:/>|>([\\s\\S]*?)</${P}c>)`, 'g')
  for (const r of xml.matchAll(rowRe)) {
    const row: string[] = []
    let next = 0
    for (const c of (r[1] ?? '').matchAll(cellRe)) {
      const tag = c[1], body = c[2] ?? ''
      const ref = attr(tag, 'r')
      const col = ref ? colIndex(ref) : next
      next = col + 1
      const type = attr(tag, 't')
      const v = body.match(new RegExp(`<${P}v(?:\\s[^>]*)?>([\\s\\S]*?)</${P}v>`))?.[1]
      let text = ''
      if (type === 's') text = v !== undefined ? shared[Number(v)] ?? '' : ''
      else if (type === 'inlineStr') text = runs(body)
      else if (type === 'b') text = v === '1' ? 'TRUE' : v === '0' ? 'FALSE' : ''
      else if (type === 'e') text = ''
      else text = v !== undefined ? decode(v) : ''
      if (text !== '') row[col] = text
    }
    rows.push(Array.from(row, (x) => x ?? ''))
  }
  return rows
}

export function readXlsx(bytes: Uint8Array): ReadSheet[] {
  if (isOldXls(bytes)) throw new Error('This is an old Excel .xls file, which cannot be read here. Save it as .xlsx or .csv in Excel and upload that.')
  if (!isZip(bytes)) throw new Error('This file is not an Excel .xlsx workbook.')
  let files: Record<string, Uint8Array>
  try { files = unzipSync(bytes, { filter: (f) => f.name.startsWith('xl/') && f.name.endsWith('.xml') || f.name.endsWith('.rels') }) }
  catch { throw new Error('This .xlsx file could not be opened (it may be damaged or password-protected).') }
  const text = (name: string) => (files[name] ? strFromU8(files[name]) : '')
  const shared = [...text('xl/sharedStrings.xml').matchAll(new RegExp(`<${P}si\\b[^>]*>([\\s\\S]*?)</${P}si>`, 'g'))].map((m) => runs(m[1]))
  // Sheets in workbook order, through the relationships file; else every worksheet file.
  const rels = new Map([...text('xl/_rels/workbook.xml.rels').matchAll(/<(?:[\w.-]+:)?Relationship\b([^>]*)>/g)]
    .map((m) => [attr(m[1], 'Id') ?? '', (attr(m[1], 'Target') ?? '').replace(/^\/?(xl\/)?/, 'xl/')]))
  const listed = [...text('xl/workbook.xml').matchAll(new RegExp(`<${P}sheet\\b([^>]*)/?>`, 'g'))]
    .map((m) => ({ name: decode(attr(m[1], 'name') ?? 'Sheet'), path: rels.get(attr(m[1], 'r:id') ?? '') ?? '' }))
    .filter((s) => files[s.path])
  const sheets = listed.length ? listed : Object.keys(files).filter((f) => /^xl\/worksheets\/[^/]+\.xml$/.test(f)).sort()
    .map((path, i) => ({ name: `Sheet${i + 1}`, path }))
  if (!sheets.length) throw new Error('This .xlsx file has no worksheets.')
  return sheets.map((s) => ({ name: s.name, rows: sheetRows(text(s.path), shared) }))
}

/**
 * Cells as text for the tagger: " | " between a row's cells (with a tab or space between them EXTRACT
 * reads "MDM2<tab>0.91" as the name "MDM2 0"), one line per row, a blank line between sheets.
 */
export const sheetsToText = (sheets: ReadSheet[]) =>
  sheets.map((s) => s.rows.map((r) => r.filter((c) => c.trim()).join(' | ')).filter(Boolean).join('\n')).filter(Boolean).join('\n\n')
