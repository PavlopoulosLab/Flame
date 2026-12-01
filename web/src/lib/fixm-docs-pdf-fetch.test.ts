import { describe, expect, it } from 'vitest'
import { PDFDocument } from 'pdf-lib'
import * as pdfText from './pdfText'

const mark = new Map([[0, [{ rect: [20, 148, 50, 162] as [number, number, number, number], color: [0, 0, 1] as [number, number, number], text: 'TP53 (Gene)' }]]])

// M15: an encrypted PDF (owner password only) must not give a broken annotated copy.
describe('M15: annotatePdf refuses encrypted PDFs', () => {
  it('throws a plain error when the PDF has an /Encrypt dictionary', async () => {
    const doc = await PDFDocument.create()
    doc.addPage([300, 200])
    const ctx = doc.context
    ctx.trailerInfo.Encrypt = ctx.register(ctx.obj({ Filter: 'Standard', V: 2, R: 3, Length: 128, P: -3904 }))
    const bytes = await doc.save({ useObjectStreams: false })
    expect((await PDFDocument.load(bytes, { ignoreEncryption: true })).isEncrypted).toBe(true)   // the fixture is what a restricted PDF looks like to pdf-lib
    await expect(pdfText.annotatePdf(bytes, mark)).rejects.toThrow(/copy or print restrictions/)
  })

  it('still annotates an ordinary PDF', async () => {
    const doc = await PDFDocument.create()
    doc.addPage([300, 200])
    const out = await pdfText.annotatePdf(await doc.save(), mark)
    expect((await PDFDocument.load(out)).getPage(0).node.Annots()?.size()).toBe(1)
  })
})

// M107: text past 500,000 characters must reach the tagger too, in parts split between pages.
describe('M107: textChunks', () => {
  const chunks = (pdfText as unknown as { textChunks?: (p: string[], c?: number, w?: number) => string[] }).textChunks
  const page = (i: number, n: number) => `Page${i} ` + 'gene '.repeat(Math.floor((n - 7) / 5))

  it('splits a 150-page, 600,000-character PDF into parts of at most 500,000 characters, at page ends', () => {
    expect(chunks).toBeTypeOf('function')
    const pages = Array.from({ length: 150 }, (_, i) => page(i, 4000))
    const parts = chunks!(pages)
    expect(parts.length).toBe(2)
    parts.forEach((p) => expect(p.length).toBeLessThanOrEqual(500_000))
    expect(parts.join('\n\n')).toBe(pages.join('\n\n'))          // nothing dropped, nothing cut inside a page
    expect(parts[1].startsWith('Page')).toBe(true)
  })

  it('keeps one part for a short PDF', () => {
    expect(chunks!(['TP53 and BRCA1', 'EGFR'])).toEqual(['TP53 and BRCA1\n\nEGFR'])
  })

  it('respects the word limit and splits a page over the limit between words', () => {
    const parts = chunks!(['a b c d e f g h i j'], 1000, 4)
    expect(parts.map((p) => p.trim().split(/\s+/).length).every((n) => n <= 4)).toBe(true)
    expect(parts.join('').split(/\s+/).filter(Boolean)).toEqual('a b c d e f g h i j'.split(' '))
    const long = chunks!(['x'.repeat(30) + ' ' + 'y'.repeat(5)], 12)
    long.forEach((p) => expect(p.length).toBeLessThanOrEqual(12))
    expect(long.join('').replace(/\s/g, '')).toBe('x'.repeat(30) + 'y'.repeat(5))
  })
})
