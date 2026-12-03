import { strToU8, zipSync } from 'fflate'
import { describe, expect, it } from 'vitest'
import { TEXT_FILE_ACCEPT, TEXT_MAX_CHARS, bytesToText, bytesToTextInfo, capText, decodeText, legacyNote, notCsv } from './textFile'

describe('files for From text → Paste text', () => {
  it('takes CSV files only', () => {
    expect(TEXT_FILE_ACCEPT).toBe('.csv')
    expect(notCsv('genes.csv')).toBeNull()
    expect(notCsv('GENES.CSV')).toBeNull()
    expect(notCsv('book.xlsx')).toMatch(/^book\.xlsx is not a CSV file\. Excel files cannot be read here: save the sheet as CSV/)
    expect(notCsv('old.xls')).toMatch(/save the sheet as CSV/)
    expect(notCsv('notes.txt')).toBe('notes.txt is not a CSV file. Only .csv files can be uploaded here.')
  })

  it('reads CSV as UTF-8 without a byte-order mark; tabs become " | "', () => {
    expect(bytesToText(strToU8('﻿gene,note\nTP53,"tumour, suppressor"\n'))).toBe('gene,note\nTP53,"tumour, suppressor"\n')
    expect(bytesToText(strToU8('Gène α\tβ-catenin'))).toBe('Gène α | β-catenin')
    expect(bytesToText(strToU8('gene\tp\nMDM2 \t\t0.91\n'))).toBe('gene | p\nMDM2 | 0.91\n')
    expect(bytesToTextInfo(strToU8('Sjögren')).legacy).toBe(false)
  })

  it('reads a file that is not UTF-8 as Windows-1252 and says so', () => {
    const ansi = Uint8Array.of(0x53, 0x6a, 0xf6, 0x67, 0x72, 0x65, 0x6e, 0x20, 0x80)   // "Sjögren €" in Windows-1252
    expect(decodeText(ansi)).toEqual({ text: 'Sjögren €', legacy: true })
    expect(bytesToTextInfo(ansi)).toEqual({ text: 'Sjögren €', legacy: true })
    expect(legacyNote('a.csv')).toMatch(/^a\.csv is not saved as UTF-8, so it was read as Windows-1252/)
  })

  it('refuses an Excel workbook renamed to .csv, and binary files', () => {
    expect(() => bytesToText(zipSync({ 'xl/workbook.xml': strToU8('<workbook/>') }))).toThrow(/save the sheet as CSV/)
    expect(() => bytesToText(Uint8Array.of(0xd0, 0xcf, 0x11, 0xe0, 0, 0))).toThrow(/save the sheet as CSV/)
    expect(() => bytesToText(Uint8Array.of(65, 0, 66, 0))).toThrow(/not a CSV text file/)
  })

  it('cuts text to what the tagger takes and says how long it was', () => {
    expect(capText('abc')).toEqual({ text: 'abc', total: 3, capped: false })
    const c = capText('x'.repeat(TEXT_MAX_CHARS + 10))
    expect([c.text.length, c.total, c.capped]).toEqual([TEXT_MAX_CHARS, TEXT_MAX_CHARS + 10, true])
  })
})
