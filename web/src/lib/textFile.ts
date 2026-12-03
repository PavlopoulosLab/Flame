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
 * Text of a file as UTF-8; a file that is not valid UTF-8 is read as Windows-1252 (what Excel on
 * Windows writes for "CSV (Comma delimited)"), and `legacy` says so, so the user can be told.
 */
export function decodeText(bytes: Uint8Array): { text: string; legacy: boolean } {
  try { return { text: new TextDecoder('utf-8', { fatal: true }).decode(bytes), legacy: false } }
  catch { return { text: new TextDecoder('windows-1252').decode(bytes), legacy: true } }
}

/** What to tell the user about a file read as Windows-1252. */
export const legacyNote = (name: string) =>
  `${name} is not saved as UTF-8, so it was read as Windows-1252 (Excel's "CSV (Comma delimited)"). If some letters look wrong, save it as "CSV UTF-8" and open it again.`

/**
 * The text of an uploaded CSV file, without a byte-order mark (UTF-8, or Windows-1252 when it is
 * not UTF-8: see decodeText). A workbook renamed to .csv is refused by its content. Tabs become
 * " | ": across a tab or space EXTRACT joins a name to the next cell ("MDM2<tab>0.91" is read as
 * "MDM2 0"); commas and "|" keep them apart.
 */
export function bytesToTextInfo(bytes: Uint8Array): { text: string; legacy: boolean } {
  if (isZip(bytes) || isOle(bytes)) throw new Error(SAVE_AS_CSV)
  const { text, legacy } = decodeText(bytes)
  if (text.slice(0, 2000).includes('\u0000')) throw new Error('This file is not a CSV text file.')
  return { text: text.replace(/^﻿/, '').replace(/[ ]*\t[ \t]*/g, ' | '), legacy }
}

export const bytesToText = (bytes: Uint8Array): string => bytesToTextInfo(bytes).text

export async function fileToText(file: File): Promise<{ text: string; legacy: boolean }> {
  return bytesToTextInfo(new Uint8Array(await file.arrayBuffer()))
}

/** Text cut to what the tagger takes, and how long it was (to say what was left out). */
export function capText(text: string, max = TEXT_MAX_CHARS): { text: string; total: number; capped: boolean } {
  return text.length > max ? { text: text.slice(0, max), total: text.length, capped: true } : { text, total: text.length, capped: false }
}
