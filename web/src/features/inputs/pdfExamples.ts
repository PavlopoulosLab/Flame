/**
 * Example papers for "From text" → PDF document, served from public/examples/pdf/. Each opens in
 * its own tab and is annotated like a PDF the user chose; the citation is shown while it is open.
 */
export interface PdfExample {
  /** File in public/examples/pdf/. */
  path: string
  /** Name of the tab (and of the downloaded annotated PDF). */
  name: string
  cite: string
  doi: string
  license: string
}

export const PDF_EXAMPLES: PdfExample[] = [
  {
    path: 'xiahou2017-nmi-ifp35-damps.pdf', name: 'Xiahou 2017 - NMI and IFP35 as DAMPs.pdf',
    cite: 'Xiahou Z et al. (2017) NMI and IFP35 serve as proinflammatory DAMPs during cellular infection and injury. Nat Commun 8:950',
    doi: '10.1038/s41467-017-00930-9', license: 'CC BY 4.0',
  },
  {
    path: 'milligan2013-gpcr-oligomerization.pdf', name: 'Milligan 2013 - GPCR oligomerization.pdf',
    cite: 'Milligan G (2013) The prevalence, maintenance, and relevance of G protein–coupled receptor oligomerization. Mol Pharmacol 84:158–169',
    doi: '10.1124/mol.113.084780', license: '© ASPET',
  },
]

/** A PDF file starts with "%PDF-" (a missing file can come back as the app's HTML page). */
export const isPdf = (bytes: Uint8Array) => bytes.length > 4 && String.fromCharCode(...bytes.subarray(0, 5)) === '%PDF-'

/** Fetch one example as a File, as if the user had chosen it. */
export async function fetchExamplePdf(e: PdfExample, base = import.meta.env.BASE_URL): Promise<File> {
  const r = await fetch(`${base}examples/pdf/${e.path}`)
  const bytes = r.ok ? new Uint8Array(await r.arrayBuffer()) : new Uint8Array()
  if (!isPdf(bytes)) throw new Error(`The example PDF "${e.name.replace(/\.pdf$/i, '')}" could not be loaded${r.ok ? '' : ` (HTTP ${r.status})`}.`)
  return new File([bytes as BlobPart], e.name, { type: 'application/pdf' })
}
