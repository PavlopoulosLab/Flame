/// <reference types="node" />
import { readFileSync } from 'node:fs'
import { describe, expect, it } from 'vitest'
import { readSheetBytes, sheetUnits } from '../../lib/sheetFile'
import { SHEET_EXAMPLES } from './sheetExamples'
// The shipped files, so the test checks what the app serves.
const bytesOf = (path: string) => new Uint8Array(readFileSync(new URL(`../../../public/examples/sheets/${path}`, import.meta.url)))

describe('example spreadsheets for From text → Spreadsheet', () => {
  it('ships two CSV files that read into tables with text', () => {
    expect(SHEET_EXAMPLES.map((e) => e.path)).toEqual(['cancer-drug-targets.csv', 'tp53-interactors.csv'])
    for (const e of SHEET_EXAMPLES) {
      expect(e.about.length).toBeGreaterThan(20)
      const sheets = readSheetBytes(bytesOf(e.path), e.name)
      expect(sheetUnits(sheets).length).toBeGreaterThan(10)
    }
  })

  it('has the expected columns', () => {
    const targets = readSheetBytes(bytesOf('cancer-drug-targets.csv'), 'cancer-drug-targets.csv')[0]
    expect(targets.rows[0]).toEqual(['Gene', 'Protein', 'Drug', 'Disease', 'Tissue', 'Mechanism', 'Note'])
    expect(targets.rows).toHaveLength(16)
    expect(targets.rows.find((r) => r[0] === 'PARP1')?.[6]).toMatch(/^Binds DNA strand breaks/)
    const csv = readSheetBytes(bytesOf('tp53-interactors.csv'), 'tp53-interactors.csv')[0]
    expect(csv.rows[0]).toEqual(['Interactor', 'Relation to TP53', 'Context'])
    expect(csv.rows.find((r) => r[0] === 'ATM')?.[2]).toBe('ionizing radiation, ataxia telangiectasia')
  })
})
