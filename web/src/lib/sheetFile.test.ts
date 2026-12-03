import { describe, expect, it } from 'vitest'
import { buildXlsx } from './xlsx'
import { columnName, guessDelimiter, parseDelimited, readSheetBytes, rowPlaces, sheetTexts, sheetUnits } from './sheetFile'
const enc = (s: string) => new TextEncoder().encode(s)

describe('reading spreadsheet files', () => {
  it('parses CSV with quoted separators, quotes and line breaks, keeping row numbers', () => {
    expect(parseDelimited('a,"b, c","say ""hi"""\r\n\r\n"multi\nline",x\n', ',')).toEqual([
      ['a', 'b, c', 'say "hi"'], [], ['multi\nline', 'x'],
    ])
    expect(parseDelimited('﻿no newline at end', ',')).toEqual([['no newline at end']])
  })

  it('reads a quoted cell after spaces (", " between cells) without splitting it', () => {
    expect(parseDelimited('TP53, "tumor suppressor, binds MDM2"\n', ',')).toEqual([['TP53', 'tumor suppressor, binds MDM2']])
    expect(parseDelimited('a, "b,c" ,d\n', ',')).toEqual([['a', 'b,c', 'd']])
    expect(parseDelimited('a;  "x; y"  ;z', ';')).toEqual([['a', 'x; y', 'z']])
    // spaces in unquoted cells are kept, and a quote inside a cell is still literal
    expect(parseDelimited(' a , b"c" ,"d" e', ',')).toEqual([[' a ', ' b"c" ', 'd e']])
  })

  it('reads UTF-8, and a file that is not UTF-8 as Windows-1252 (Excel on Windows), saying so', () => {
    const utf8 = readSheetBytes(enc('Disease\nSjögren syndrome\nMénière disease\n'), 'd.csv')
    expect(utf8[0].rows).toEqual([['Disease'], ['Sjögren syndrome'], ['Ménière disease']])
    expect(utf8[0].legacy).toBeUndefined()
    // "Sjögren, 5µg" as Excel's "CSV (Comma delimited)" writes it: ö = 0xF6, µ = 0xB5
    const ansi = readSheetBytes(Uint8Array.of(0x53, 0x6a, 0xf6, 0x67, 0x72, 0x65, 0x6e, 0x2c, 0x35, 0xb5, 0x67, 0x0a), 'w.csv')
    expect(ansi[0].rows).toEqual([['Sjögren', '5µg']])
    expect(ansi[0].legacy).toBe(true)
  })

  it('guesses the separator', () => {
    expect(guessDelimiter('a\tb\tc\n1\t2\t3')).toBe('\t')
    expect(guessDelimiter('a;b;c\n1,5;2;3')).toBe(';')
    expect(guessDelimiter('a,b\n1,2')).toBe(',')
    expect(guessDelimiter('a,b\n1,2', 'x.tsv')).toBe('\t')
    expect(guessDelimiter('just text\nmore text')).toBe(',')
  })

  it('reads CSV files and refuses Excel workbooks by their content', () => {
    expect(readSheetBytes(enc('Gene,Note\nMDM2,"binds TP53, MDM4"\n'), 'genes.csv')).toEqual([{ name: 'genes', rows: [['Gene', 'Note'], ['MDM2', 'binds TP53, MDM4']] }])
    expect(readSheetBytes(enc('Gene;Note\nKRAS;G12C\n'), 'eu.csv')[0].rows).toEqual([['Gene', 'Note'], ['KRAS', 'G12C']])
    const xlsx = buildXlsx([{ name: 'Genes', rows: [{ Gene: 'TP53' }] }])
    expect(() => readSheetBytes(xlsx, 'renamed.csv')).toThrow(/renamed\.csv is an Excel workbook.*save the sheet as CSV/)
    expect(() => readSheetBytes(Uint8Array.of(0xd0, 0xcf, 0x11, 0xe0, 0, 0), 'old.csv')).toThrow(/Excel workbook/)
    expect(() => readSheetBytes(Uint8Array.of(1, 0, 2, 0, 3), 'x.csv')).toThrow(/not a CSV text file/)
  })

  it('turns rows into tagger text and says where mentions are', () => {
    const sheets = [{ name: 'Targets', rows: [['Gene', 'Drug'], [], ['EGFR', ' gefitinib '], ['KRAS']] }, { name: 'Notes', rows: [['EGFR note']] }]
    const units = sheetUnits(sheets)
    expect(units).toEqual([
      { sheet: 0, row: 1, text: 'Gene | Drug' }, { sheet: 0, row: 3, text: 'EGFR | gefitinib' }, { sheet: 0, row: 4, text: 'KRAS' }, { sheet: 1, row: 1, text: 'EGFR note' },
    ])
    expect(sheetTexts(sheets)).toEqual(['Gene | Drug\nEGFR | gefitinib\nKRAS', 'EGFR note'])
    // units are numbered from 1 (as countMentions numbers pages)
    expect(rowPlaces(units, ['Targets', 'Notes'], [1, 2, 3, 4])).toBe('Targets: 1, 3–4; Notes: 1')
    expect(rowPlaces(units.slice(0, 3), ['Targets'], [2, 3])).toBe('3–4')
  })

  it('names columns as Excel does', () => {
    expect([0, 25, 26, 51, 52, 701, 702].map(columnName)).toEqual(['A', 'Z', 'AA', 'AZ', 'BA', 'ZZ', 'AAA'])
  })
})
