/// <reference types="node" />
import { readFileSync } from 'node:fs'
import { describe, expect, it } from 'vitest'
import { buildXlsx } from './xlsx'
import { readXls } from './xlsRead'
import { columnName, guessDelimiter, parseDelimited, readSheetBytes, rowPlaces, sheetTexts, sheetUnits } from './sheetFile'
import { bytesToText } from './textFile'
// Real .xls workbooks written by LibreOffice (BIFF8).
const fixture = (name: string) => new Uint8Array(readFileSync(new URL(`./testdata/${name}`, import.meta.url)))
const mixedUrl = 'mixed.xls', targetsUrl = 'cancer-drug-targets.xls'
const bytesOf = fixture
const enc = (s: string) => new TextEncoder().encode(s)

describe('reading old Excel .xls (BIFF8)', () => {
  it('reads strings, numbers, booleans, formula results and empty rows', () => {
    const [data, long] = readXls(bytesOf(mixedUrl))
    expect(data.name).toBe('Data')
    expect(data.rows).toEqual([
      ['Gene', 'Value', 'Flag', 'Note'],
      ['SNCA', '3.5', 'TRUE', 'α-synuclein aggregates in Parkinson’s disease'],
      ['MDM2', '42', 'FALSE', 'MDM2–TP53 binding'],
      [],
      ['TP53', '-1e-7', '', 'TP53 & MDM2'],       // text formula
      ['BRCA1', '123456789', '', '84'],          // number formula
    ])
    expect(long.name).toBe('Long')
  })

  it('reads shared strings that run on into CONTINUE records, with 8- and 16-bit characters', () => {
    const long = readXls(bytesOf(mixedUrl))[1].rows
    expect(long).toHaveLength(1501)
    for (let i = 0; i < 1500; i++) {
      expect(long[i + 1][0]).toBe(i % 3 === 0 ? `Gene name number ${i} — 遺伝子 ${i}` : `Gene name number ${i} with padding text`)
    }
  })

  it('reads every sheet of a workbook in order', () => {
    const s = readXls(bytesOf(targetsUrl))
    expect(s.map((x) => x.name)).toEqual(['Drug targets', 'Notes'])
    expect(s[0].rows[0]).toEqual(['Gene', 'Protein', 'Drug', 'Disease', 'Tissue', 'Mechanism'])
    expect(s[0].rows[1]).toEqual(['EGFR', 'Epidermal growth factor receptor', 'gefitinib', 'non-small cell lung cancer', 'lung', 'tyrosine kinase inhibitor'])
    expect(s[0].rows).toHaveLength(16)
  })

  it('explains files it cannot read', () => {
    expect(() => readXls(Uint8Array.of(0xd0, 0xcf, 0x11, 0xe0, 0, 0))).toThrow(/could not be opened/)
  })

  it('gives "From text" → Paste text the cells of an .xls too', () => {
    expect(bytesToText(bytesOf(targetsUrl))).toMatch(/^Gene \| Protein \| Drug .*\nEGFR \| Epidermal growth factor receptor \| gefitinib/)
  })
})

describe('reading spreadsheet files', () => {
  it('parses CSV with quoted separators, quotes and line breaks, keeping row numbers', () => {
    expect(parseDelimited('a,"b, c","say ""hi"""\r\n\r\n"multi\nline",x\n', ',')).toEqual([
      ['a', 'b, c', 'say "hi"'], [], ['multi\nline', 'x'],
    ])
    expect(parseDelimited('﻿no newline at end', ',')).toEqual([['no newline at end']])
  })

  it('guesses the separator', () => {
    expect(guessDelimiter('a\tb\tc\n1\t2\t3')).toBe('\t')
    expect(guessDelimiter('a;b;c\n1,5;2;3')).toBe(';')
    expect(guessDelimiter('a,b\n1,2')).toBe(',')
    expect(guessDelimiter('a,b\n1,2', 'x.tsv')).toBe('\t')
    expect(guessDelimiter('just text\nmore text')).toBe(',')
  })

  it('reads a file by its content: xlsx, xls, CSV, and TSV text saved as .xls', () => {
    const xlsx = buildXlsx([{ name: 'Genes', rows: [{ Gene: 'TP53', Score: 2 }] }])
    expect(readSheetBytes(xlsx, 'a.xlsx')).toEqual([{ name: 'Genes', rows: [['Gene', 'Score'], ['TP53', '2']] }])
    expect(readSheetBytes(bytesOf(targetsUrl), 'b.xls')[1].name).toBe('Notes')
    expect(readSheetBytes(enc('Gene,Note\nMDM2,"binds TP53, MDM4"\n'), 'genes.csv')).toEqual([{ name: 'genes', rows: [['Gene', 'Note'], ['MDM2', 'binds TP53, MDM4']] }])
    expect(readSheetBytes(enc('Gene\tNote\nKRAS\tG12C\n'), 'export.xls')[0].rows).toEqual([['Gene', 'Note'], ['KRAS', 'G12C']])
    expect(() => readSheetBytes(Uint8Array.of(1, 0, 2, 0, 3), 'x.bin')).toThrow(/not a spreadsheet/)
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
