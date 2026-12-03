import { strToU8, zipSync } from 'fflate'
import { describe, expect, it } from 'vitest'
import { buildXlsx } from './xlsx'
import { readXlsx, sheetsToText } from './xlsxRead'
import { TEXT_MAX_CHARS, bytesToText, capText } from './textFile'

const NS = 'xmlns="http://schemas.openxmlformats.org/spreadsheetml/2006/main" xmlns:r="http://schemas.openxmlformats.org/officeDocument/2006/relationships"'

/** A workbook as Excel writes it: shared strings, two sheets whose order differs from their file names. */
function excelLike() {
  return zipSync({
    '[Content_Types].xml': strToU8('<Types/>'),
    'xl/workbook.xml': strToU8(`<workbook ${NS}><sheets><sheet name="Genes &amp; notes" sheetId="1" r:id="rId2"/><sheet name="Second" sheetId="2" r:id="rId1"/></sheets></workbook>`),
    'xl/_rels/workbook.xml.rels': strToU8('<Relationships><Relationship Id="rId1" Target="worksheets/sheet1.xml"/><Relationship Id="rId2" Target="/xl/worksheets/sheet2.xml"/><Relationship Id="rId3" Target="sharedStrings.xml"/></Relationships>'),
    'xl/sharedStrings.xml': strToU8(`<sst ${NS}><si><t>Gene</t></si><si><t xml:space="preserve">TP53 &lt;tumour&gt; suppressor</t></si>` +
      '<si><r><rPr><b/></rPr><t>BRCA</t></r><r><t>1</t></r><rPh><t>ignored</t></rPh></si><si><t>line_x000D_break</t></si></sst>'),
    // first in the workbook: sheet2.xml
    'xl/worksheets/sheet2.xml': strToU8(`<worksheet ${NS}><sheetData>` +
      '<row r="1"><c r="A1" t="s"><v>0</v></c><c r="C1" t="s" s="2"><v>1</v></c></row>' +
      '<row r="2" spans="1:3"><c r="A2" t="s"><v>2</v></c><c r="B2"><v>3.5</v></c><c r="C2" t="b"><v>1</v></c></row>' +
      '<row r="3"/><row r="4"><c r="A4" t="str"><f>A1&amp;"x"</f><v>Genex</v></c><c r="B4" t="e"><v>#N/A</v></c><c r="D4" s="1"/></row>' +
      '</sheetData></worksheet>'),
    'xl/worksheets/sheet1.xml': strToU8(`<x:worksheet xmlns:x="http://schemas.openxmlformats.org/spreadsheetml/2006/main"><x:sheetData>` +
      '<x:row r="1"><x:c r="B1" t="inlineStr"><x:is><x:t>EGFR &amp; KRAS</x:t></x:is></x:c><x:c r="A1" t="s"><x:v>3</x:v></x:c></x:row>' +
      '</x:sheetData></x:worksheet>'),
  })
}

describe('reading .xlsx', () => {
  it('reads shared, rich and inline strings, numbers, booleans and formula results in workbook order', () => {
    const sheets = readXlsx(excelLike())
    expect(sheets.map((s) => s.name)).toEqual(['Genes & notes', 'Second'])
    expect(sheets[0].rows).toEqual([
      ['Gene', '', 'TP53 <tumour> suppressor'],
      ['BRCA1', '3.5', 'TRUE'],
      [],
      ['Genex'],
    ])
    // Cells out of order in the file land in their own columns; the namespace prefix is accepted.
    expect(sheets[1].rows).toEqual([['line\rbreak', 'EGFR & KRAS']])
    expect(sheetsToText(sheets)).toBe('Gene | TP53 <tumour> suppressor\nBRCA1 | 3.5 | TRUE\nGenex\n\nline\rbreak | EGFR & KRAS')
  })

  it("reads Flame's own Excel exports", () => {
    const bytes = buildXlsx([{ name: 'Terms', rows: [{ term: 'apoptosis', genes: 'TP53, BAX', p: 0.001 }] }, { name: 'Empty', rows: [] }])
    const sheets = readXlsx(bytes)
    expect(sheets.map((s) => s.name)).toEqual(['Terms', 'Empty'])
    expect(sheets[0].rows).toEqual([['term', 'genes', 'p'], ['apoptosis', 'TP53, BAX', '0.001']])
    expect(sheetsToText(sheets)).toBe('term | genes | p\napoptosis | TP53, BAX | 0.001')
  })

  it('finds the worksheets without a workbook file', () => {
    const bytes = zipSync({ 'xl/worksheets/sheet1.xml': strToU8(`<worksheet ${NS}><sheetData><row r="1"><c r="A1" t="inlineStr"><is><t>MYC</t></is></c></row></sheetData></worksheet>`) })
    expect(readXlsx(bytes)).toEqual([{ name: 'Sheet1', rows: [['MYC']] }])
  })

  it('explains old .xls files, other files and damaged workbooks', () => {
    const xls = Uint8Array.of(0xd0, 0xcf, 0x11, 0xe0, 0xa1, 0xb1, 0x1a, 0xe1, 0, 0)
    expect(() => readXlsx(xls)).toThrow(/old Excel \.xls.*save it as \.xlsx or \.csv/i)
    expect(() => readXlsx(strToU8('a,b\n1,2'))).toThrow('not an Excel .xlsx workbook')
    expect(() => readXlsx(Uint8Array.of(0x50, 0x4b, 3, 4, 9, 9))).toThrow('could not be opened')
    expect(() => readXlsx(zipSync({ 'word/document.xml': strToU8('<w/>') }))).toThrow('no worksheets')
  })
})

describe('files for From text', () => {
  it('reads CSV, TSV and text as UTF-8 without a byte-order mark; workbooks by content, not by name', () => {
    expect(bytesToText(strToU8('\uFEFFgene,note\nTP53,"tumour, suppressor"\n'))).toBe('gene,note\nTP53,"tumour, suppressor"\n')
    expect(bytesToText(strToU8('Gène α\tβ-catenin'))).toBe('Gène α | β-catenin')
    expect(bytesToText(strToU8('gene\tp\nMDM2 \t\t0.91\n'))).toBe('gene | p\nMDM2 | 0.91\n')
    expect(bytesToText(excelLike())).toContain('BRCA1 | 3.5 | TRUE')
    expect(() => bytesToText(Uint8Array.of(0xd0, 0xcf, 0x11, 0xe0, 0, 0))).toThrow(/\.xls/)
  })

  it('cuts text to what the tagger takes and says how long it was', () => {
    expect(capText('abc')).toEqual({ text: 'abc', total: 3, capped: false })
    const long = 'x'.repeat(TEXT_MAX_CHARS + 10)
    const c = capText(long)
    expect([c.text.length, c.total, c.capped]).toEqual([TEXT_MAX_CHARS, TEXT_MAX_CHARS + 10, true])
  })
})
