import { readXls } from './xlsRead'
import { isOldXls, readXlsx, sheetsToText } from './xlsxRead'

/** Files the "From text" box takes: plain text, CSV/TSV tables and Excel workbooks. */
export const TEXT_FILE_ACCEPT = '.txt,.csv,.tsv,.xlsx,.xls'
/** The EXTRACT tagger takes at most this many characters (EXTRACT_TEXT_MAX_CHARS on the server). */
export const TEXT_MAX_CHARS = 500000

/**
 * The text of an uploaded file, read by its content rather than its name: an Excel workbook
 * gives its cells (" | " between cells, one line per row), anything else is read as UTF-8 text.
 * An old binary .xls workbook is read too (Many sites save tab-separated text as ".xls": that is read as text). Tabs
 * (TSV columns) become " | " as well: across a tab or space EXTRACT joins a name to the next
 * cell ("MDM2<tab>0.91" is read as "MDM2 0"); commas and "|" keep them apart.
 */
export function bytesToText(bytes: Uint8Array): string {
  if (isOldXls(bytes)) return sheetsToText(readXls(bytes))
  if (bytes[0] === 0x50 && bytes[1] === 0x4b) return sheetsToText(readXlsx(bytes))
  return new TextDecoder().decode(bytes).replace(/^\uFEFF/, '').replace(/[ ]*\t[ \t]*/g, ' | ')
}

export async function fileToText(file: File): Promise<string> {
  return bytesToText(new Uint8Array(await file.arrayBuffer()))
}

/** Text cut to what the tagger takes, and how long it was (to say what was left out). */
export function capText(text: string, max = TEXT_MAX_CHARS): { text: string; total: number; capped: boolean } {
  return text.length > max ? { text: text.slice(0, max), total: text.length, capped: true } : { text, total: text.length, capped: false }
}
