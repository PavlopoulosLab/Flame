import { describe, expect, it } from 'vitest'
import { EXPORT_COLUMNS, countMentions, entityRows, exportRows, exportSheets, pageRanges, sortRows, type TaggedEntity } from './pdfEntities'

const KINDS = [{ id: 'genes', label: 'Genes / proteins' }, { id: 'chemicals', label: 'Chemicals' }, { id: 'process', label: 'GO processes' }]
const e = (name: string, kind: string, id: string): TaggedEntity => ({ name, kind, id, url: `https://example.org/${id}` })

const pages = [
  'TP53 binds MDM2. Insulin and insulin signalling; p53 again.',  // page 1
  'No names here.',                                               // page 2
  'MDM2 and TP53. apoptosis',                                     // page 3
  'TP53',                                                         // page 4
]
const entities = [
  e('TP53', 'genes', 'ENSP1'), e('p53', 'genes', 'ENSP1'), e('p53', 'genes', 'ENSP9'),
  e('MDM2', 'genes', 'ENSP2'), e('MDM2', 'genes', 'ENSP3'),
  e('Insulin', 'genes', 'ENSP4'), e('Insulin', 'chemicals', 'CIDs00001'),
  e('apoptosis', 'process', 'GO:0006915'), e('apoptosis', 'process', 'GO:0097194'),
]

describe('mentions per page', () => {
  it('counts every mention, a name tagged as two kinds for each, with the pages it is on', () => {
    const m = countMentions(pages, entities)
    expect(m.get('genes\u0001TP53')).toEqual({ count: 3, pages: [1, 3, 4] })
    expect(m.get('genes\u0001MDM2')).toEqual({ count: 2, pages: [1, 3] })
    expect(m.get('genes\u0001p53')).toEqual({ count: 1, pages: [1] })
    // "Insulin" is a gene and a chemical: the one mention counts for both ("insulin" in lower case is another name).
    expect(m.get('genes\u0001Insulin')).toEqual({ count: 1, pages: [1] })
    expect(m.get('chemicals\u0001Insulin')).toEqual({ count: 1, pages: [1] })
    expect(m.get('process\u0001apoptosis')).toEqual({ count: 1, pages: [3] })
  })
})

describe('entity rows', () => {
  const rows = entityRows(entities, countMentions(pages, entities))
  const row = (kind: string, id: string) => rows.find((r) => r.kind === kind && r.id === id)!

  it('has one row per kind and ID, with all its names, mentions and pages', () => {
    expect(rows).toHaveLength(8)
    expect(row('genes', 'ENSP1')).toMatchObject({ names: ['TP53', 'p53'], mentions: 4, pages: [1, 3, 4] })
    expect(row('chemicals', 'CIDs00001')).toMatchObject({ names: ['Insulin'], mentions: 1 })
  })

  it('is ambiguous only when every one of its names also names another entry', () => {
    // TP53 names ENSP1 alone, so ENSP1 is not ambiguous although p53 also names ENSP9.
    expect(row('genes', 'ENSP1').ambiguous).toBe(false)
    expect(row('genes', 'ENSP9').ambiguous).toBe(true)
    expect(row('genes', 'ENSP2').ambiguous).toBe(true)
    // The same name in another kind does not make it ambiguous.
    expect(row('genes', 'ENSP4').ambiguous).toBe(false)
    expect(row('process', 'GO:0006915').ambiguous).toBe(true)
  })

  it('sorts by any column, both ways', () => {
    const genes = rows.filter((r) => r.kind === 'genes')
    expect(sortRows(genes, 'mentions', -1).map((r) => r.id)[0]).toBe('ENSP1')
    expect(sortRows(genes, 'name', 1).map((r) => r.names[0])).toEqual(['Insulin', 'MDM2', 'MDM2', 'p53', 'TP53'])
    expect(sortRows(genes, 'id', -1).map((r) => r.id)).toEqual(['ENSP9', 'ENSP4', 'ENSP3', 'ENSP2', 'ENSP1'])
    expect(sortRows(rows, 'page', 1).at(-1)!.id).toMatch(/^GO:/)          // first mentioned on page 3
    expect(genes.map((r) => r.id)).toEqual(['ENSP1', 'ENSP9', 'ENSP2', 'ENSP3', 'ENSP4'])   // not sorted in place
  })
})

describe('exports', () => {
  it('writes page lists as ranges', () => {
    expect(pageRanges([1, 2, 3, 7, 9, 10])).toBe('1–3, 7, 9–10')
    expect(pageRanges([4])).toBe('4')
    expect(pageRanges([])).toBe('')
  })

  it('gives all entities on one sheet, then one sheet per kind found', () => {
    const rows = entityRows(entities, countMentions(pages, entities))
    const sheets = exportSheets(rows, KINDS)
    expect(sheets.map((s) => s.name)).toEqual(['All entities', 'Genes / proteins', 'Chemicals', 'GO processes'])
    expect(sheets.every((s) => s.columns === EXPORT_COLUMNS)).toBe(true)
    expect(sheets[0].rows).toHaveLength(8)
    expect(sheets[1].rows[0]).toEqual({ Name: 'TP53; p53', Type: 'Genes / proteins', ID: 'ENSP1', Mentions: 4, Pages: '1, 3–4', Ambiguous: '', Link: 'https://example.org/ENSP1' })
    expect(sheets[2].rows).toHaveLength(1)
    // A kind without entities gets no sheet.
    expect(exportSheets(rows.filter((r) => r.kind !== 'chemicals'), KINDS).map((s) => s.name)).toEqual(['All entities', 'Genes / proteins', 'GO processes'])
    expect(exportRows(rows, KINDS).map((r) => r.Type)).toEqual([...Array(5).fill('Genes / proteins'), 'Chemicals', 'GO processes', 'GO processes'])
  })
})
