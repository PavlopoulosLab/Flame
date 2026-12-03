/** Files the "From text" box takes: CSV only (Excel workbooks are not read; save them as CSV). */
export const TEXT_FILE_ACCEPT = '.csv'
/** The EXTRACT tagger takes at most this many characters (EXTRACT_TEXT_MAX_CHARS on the server). */
export const TEXT_MAX_CHARS = 500000

const isZip = (b: Uint8Array) => b[0] === 0x50 && b[1] === 0x4b                       // .xlsx (and other zipped files)
const isOle = (b: Uint8Array) => [0xd0, 0xcf, 0x11, 0xe0].every((x, i) => b[i] === x)  // old .xls
export const SAVE_AS_CSV = 'Excel files cannot be read here: save the sheet as CSV (File → Save As → CSV) and upload that.'

/** A file the box takes: a .csv name; checked before the file is read. */
export const notCsv = (name: string) => (/\.csv$/i.test(name) ? null : `${name} is not a CSV file. ${/\.xlsx?$/i.test(name) ? SAVE_AS_CSV : 'Only .csv files can be uploaded here.'}`)

/**
 * The text of an uploaded CSV file, as UTF-8 without a byte-order mark. A workbook renamed to
 * .csv is refused by its content. Tabs become " | ": across a tab or space EXTRACT joins a name
 * to the next cell ("MDM2<tab>0.91" is read as "MDM2 0"); commas and "|" keep them apart.
 */
export function bytesToText(bytes: Uint8Array): string {
  if (isZip(bytes) || isOle(bytes)) throw new Error(SAVE_AS_CSV)
  const text = new TextDecoder().decode(bytes)
  if (text.slice(0, 2000).includes('\u0000')) throw new Error('This file is not a CSV text file.')
  return text.replace(/^﻿/, '').replace(/[ ]*\t[ \t]*/g, ' | ')
}

export async function fileToText(file: File): Promise<string> {
  return bytesToText(new Uint8Array(await file.arrayBuffer()))
}

/** Text cut to what the tagger takes, and how long it was (to say what was left out). */
export function capText(text: string, max = TEXT_MAX_CHARS): { text: string; total: number; capped: boolean } {
  return text.length > max ? { text: text.slice(0, max), total: text.length, capped: true } : { text, total: text.length, capped: false }
}
