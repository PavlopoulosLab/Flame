import { afterEach, describe, expect, it, vi } from 'vitest'
import { PDF_EXAMPLES, fetchExamplePdf, isPdf } from './pdfExamples'
// The shipped files, as data URLs (Vite ?inline), so the test checks what the app serves.
import xiahou from '../../../public/examples/pdf/xiahou2017-nmi-ifp35-damps.pdf?inline'
import milligan from '../../../public/examples/pdf/milligan2013-gpcr-oligomerization.pdf?inline'

const shipped: Record<string, string> = { 'xiahou2017-nmi-ifp35-damps.pdf': xiahou, 'milligan2013-gpcr-oligomerization.pdf': milligan }
const bytesOf = (path: string) => Uint8Array.from(atob(shipped[path].split(',')[1]), (c) => c.charCodeAt(0))

describe('example PDFs for From text → PDF document', () => {
  afterEach(() => vi.unstubAllGlobals())

  it('ships every example as a real PDF with a citation, DOI and licence', () => {
    expect(PDF_EXAMPLES).toHaveLength(2)
    for (const e of PDF_EXAMPLES) {
      expect(shipped[e.path]).toMatch(/^data:application\/pdf;base64,/)
      expect(isPdf(bytesOf(e.path))).toBe(true)
      expect(e.name).toMatch(/\.pdf$/)
      expect(e.doi).toMatch(/^10\.\d{4,}\//)
      expect(e.cite.length).toBeGreaterThan(20)
      expect(e.license).not.toBe('')
    }
    expect(new Set(PDF_EXAMPLES.map((e) => e.name)).size).toBe(PDF_EXAMPLES.length)
  })

  it('loads an example as a named PDF file', async () => {
    const bytes = bytesOf(PDF_EXAMPLES[0].path)
    const fetchMock = vi.fn(async () => new Response(bytes, { status: 200 }))
    vi.stubGlobal('fetch', fetchMock)
    const f = await fetchExamplePdf(PDF_EXAMPLES[0], '/flame/')
    expect(fetchMock).toHaveBeenCalledWith(`/flame/examples/pdf/${PDF_EXAMPLES[0].path}`)
    expect([f.name, f.type, f.size]).toEqual([PDF_EXAMPLES[0].name, 'application/pdf', bytes.length])
  })

  it('says so when the server answers with the app page or an error instead of the PDF', async () => {
    vi.stubGlobal('fetch', vi.fn(async () => new Response('<!doctype html><html></html>', { status: 200 })))
    await expect(fetchExamplePdf(PDF_EXAMPLES[1], '/')).rejects.toThrow('could not be loaded')
    vi.stubGlobal('fetch', vi.fn(async () => new Response('', { status: 404 })))
    await expect(fetchExamplePdf(PDF_EXAMPLES[1], '/')).rejects.toThrow('(HTTP 404)')
  })
})
