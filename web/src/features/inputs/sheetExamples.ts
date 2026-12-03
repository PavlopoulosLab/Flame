/**
 * Example spreadsheets for "From text" → Spreadsheet, served from public/examples/sheets/. Made
 * for Flame (facts from UniProt, DrugBank and textbook biology); each opens in its own tab.
 */
export interface SheetExample { path: string; name: string; about: string }

export const SHEET_EXAMPLES: SheetExample[] = [
  { path: 'cancer-drug-targets.xlsx', name: 'cancer-drug-targets.xlsx',
    about: 'Excel workbook with two sheets: 15 approved cancer drugs with their target gene, disease, tissue and mechanism; notes on the biology of eight targets' },
  { path: 'tp53-interactors.csv', name: 'tp53-interactors.csv',
    about: 'CSV table of 12 TP53 interactors and target genes, with how they act on TP53' },
]

/** Fetch one example as a File, as if the user had chosen it. */
export async function fetchExampleSheet(e: SheetExample, base = import.meta.env.BASE_URL): Promise<File> {
  const r = await fetch(`${base}examples/sheets/${e.path}`)
  const bytes = r.ok ? new Uint8Array(await r.arrayBuffer()) : new Uint8Array()
  // A missing file can come back as the app's HTML page.
  const html = bytes.length > 0 && /^\s*<(!doctype|html)/i.test(new TextDecoder().decode(bytes.subarray(0, 64)))
  if (!bytes.length || html) throw new Error(`The example "${e.name}" could not be loaded${r.ok ? '' : ` (HTTP ${r.status})`}.`)
  return new File([bytes as BlobPart], e.name)
}
