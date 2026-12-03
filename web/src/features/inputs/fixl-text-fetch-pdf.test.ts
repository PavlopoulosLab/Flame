import { beforeEach, describe, expect, it, vi } from 'vitest'

// L13 and L24 (PdfAnnotate). No DOM here: React's hooks are replaced by a tiny store (effects run
// when their dependencies change), the components are called as functions and PDF.js is a stub.
const h = vi.hoisted(() => ({ slots: [] as unknown[], i: 0, fx: [] as (() => void)[], saved: [] as string[],
  calls: [] as { path: string; body: any; resolve: (v: unknown) => void; reject: (e: unknown) => void }[] }))
const PAGE = 'Insulin aside, insulin binds the insulin receptor and TP53 does not.'

vi.mock('react', async (orig) => {
  const actual = await orig<typeof import('react')>()
  const slot = (init: () => unknown) => { const k = h.i++; if (!(k in h.slots)) h.slots[k] = init(); return k }
  // Refs start as this stand-in element; abort() covers the Stop ref (an AbortController in the app, null at first).
  const el = { style: { setProperty: () => {} }, replaceChildren: () => {}, getBoundingClientRect: () => ({ left: 0, top: 0 }), parentElement: null, clientWidth: 900, abort: () => {} }
  return {
    ...actual,
    useState: (init: unknown) => {
      const k = slot(() => (typeof init === 'function' ? (init as () => unknown)() : init))
      return [h.slots[k], (v: unknown) => { h.slots[k] = typeof v === 'function' ? (v as (c: unknown) => unknown)(h.slots[k]) : v }]
    },
    useRef: (init: unknown) => h.slots[slot(() => ({ current: init ?? { ...el } }))],
    useMemo: (f: () => unknown) => { h.i++; return f() },
    useEffect: (f: () => void, deps?: unknown[]) => {
      const k = h.i++, prev = h.slots[k] as unknown[] | undefined
      if (!(k in h.slots) || !deps || deps.some((d, j) => !Object.is(d, prev?.[j]))) { h.slots[k] = deps; h.fx.push(f) }
    },
  }
})
vi.mock('pdfjs-dist/build/pdf.worker.min.mjs?url', () => ({ default: '' }))
vi.mock('pdfjs-dist', () => {
  const viewport = (scale: number) => ({ width: 600 * scale, height: 800 * scale, scale, convertToPdfPoint: (x: number, y: number) => [x, y] })
  const page = { getViewport: ({ scale }: { scale: number }) => viewport(scale), getTextContent: async () => ({ items: [{ str: PAGE, hasEOL: false }] }),
    render: () => ({ promise: Promise.resolve(), cancel: () => {} }) }
  const doc = { numPages: 1, getPage: async () => page, loadingTask: { destroy: async () => {} } }
  return { GlobalWorkerOptions: {}, getDocument: () => ({ promise: Promise.resolve(doc) }), TextLayer: class { render() { return Promise.resolve() } } }
})
vi.mock('../../lib/pdfText', async (orig) => {
  const actual = await orig<typeof import('../../lib/pdfText')>()
  return { ...actual, textLayerString: () => ({ text: PAGE, nodes: [] }), locate: (_n: unknown, pos: number) => ({ node: {}, offset: pos }), annotatePdf: async () => new Uint8Array() }
})
vi.mock('../../api/client', () => ({
  api: (path: string, opts: { body: any }) => new Promise((resolve, reject) => { h.calls.push({ path, body: opts.body, resolve, reject }) }),
  saveText: (text: string) => { h.saved.push(text) },
}))
vi.mock('../../components/ui', () => ({ BusyBar: () => null, ErrorNote: () => null, Note: () => null, OrganismPicker: () => null, Segmented: () => null }))
vi.mock('./InputModal', () => ({ SaveList: () => null }))
// Other IDs (useXrefs) are not asked here.
vi.mock('@tanstack/react-query', () => ({ useQuery: () => ({ data: undefined, isFetching: false, isPending: true, error: null }) }))

const { PdfAnnotate, addNote } = await import('./PdfAnnotate')
const { Note, OrganismPicker } = await import('../../components/ui')
const { SaveList } = await import('./InputModal')

const all = (n: any, out: any[] = []): any[] => {
  if (Array.isArray(n)) n.forEach((c) => all(c, out))
  else if (n && typeof n === 'object' && 'props' in n) { out.push(n); all(n.props.children, out); if (n.props.popup) all(n.props.popup, out) }
  return out
}
const find = (tree: any, ok: (e: any) => boolean) => all(tree).find(ok)
const flat = (c: any): string => (Array.isArray(c) ? c.map(flat).join('') : c == null || typeof c === 'boolean' ? '' : typeof c === 'object' ? flat(c.props?.children) : String(c))
const flush = async () => { for (let k = 0; k < 5; k++) await new Promise((r) => setTimeout(r, 0)) }
/** One render of the page, its document, the document's options row and its pages, then their effects. */
const cycle = () => {
  h.i = 0
  const top = PdfAnnotate({ onCreated: () => {} }) as any
  const doc = find(top, (e) => typeof e.type === 'function' && 'onOptions' in e.props)
  let docTree: any = null, options: any = null; const pages: any[] = []
  if (doc) {
    h.i = 1000; docTree = doc.type(doc.props)
    // Each document has its own options (organism, types, Annotate again): a component without hooks.
    const row = find(docTree, (e) => typeof e.type === 'function' && e.type.name === 'OptionsRow')
    options = row.type(row.props)
    // The highlight toggles (no hooks) and the entity tables (own hooks) render as parts of the document.
    const legend = find(docTree, (e) => typeof e.type === 'function' && e.type.name === 'ShowKinds')
    const tables = find(docTree, (e) => typeof e.type === 'function' && e.type.name === 'EntityTables')
    if (tables) h.i = 1500
    docTree = [docTree, legend ? legend.type(legend.props) : null, tables ? tables.type(tables.props) : null]
    all(docTree).filter((e) => typeof e.type === 'function' && 'onHits' in e.props).forEach((p, m) => { h.i = 2000 + 1000 * m; pages.push(p.type(p.props)) })
  }
  const fx = h.fx; h.fx = []; fx.forEach((f) => f())
  return { top, docTree, options, pages }
}
const settle = async () => { let r = cycle(); for (let k = 0; k < 8; k++) { await flush(); r = cycle() } return r }
const ENTITIES = [
  { name: 'insulin', kind: 'genes', id: 'ENSP_INS', url: '' },
  { name: 'insulin', kind: 'chemicals', id: 'CID_INS', url: '' },
  { name: 'TP53', kind: 'genes', id: 'ENSP_TP53', url: '' },
]
const openPdf = async () => {
  find(cycle().top, (e) => e.type === 'input' && e.props['aria-label'] === 'PDF files').props.onChange({ target: { files: [{ name: 'paper.pdf', size: 10, type: 'application/pdf', arrayBuffer: async () => new ArrayBuffer(4) }], value: '' } })
  await settle()
  const c = h.calls.filter((x) => x.path === '/inputs/textmining/annotate').at(-1)!
  c.resolve({ entities: ENTITIES })
  return settle()
}

beforeEach(() => { h.slots = []; h.calls = []; h.fx = []; h.saved = []; h.i = 0
  ;(globalThis as any).ResizeObserver = class { observe() {} disconnect() {} }
  ;(globalThis as any).window = { devicePixelRatio: 1 }
  ;(globalThis as any).document = { createRange: () => ({ setStart: () => {}, setEnd: () => {}, getClientRects: () => [{ left: 1, top: 2, width: 20, height: 10 }] }) }
})

describe('choosing PDFs: every file left out is reported', () => {
  it('reports the 10-PDF cap also when other files are in the selection', () => {
    expect(addNote(14, 13, 10)).toBe('Only PDF files can be annotated here; 1 other file was skipped. At most 10 PDFs at a time; 3 of 13 were not opened. Close a tab to open more.')
    expect(addNote(3, 1, 10)).toBe('Only PDF files can be annotated here; 2 other files were skipped.')
    expect(addNote(12, 12, 10)).toMatch(/^At most 10 PDFs at a time; 2 of 12 were not opened/)
    expect(addNote(2, 2, 10)).toBeNull()
  })
  it('shows the cap note when 13 PDFs and a .docx are chosen', async () => {
    const pdfFile = (n: number) => ({ name: `p${n}.pdf`, type: 'application/pdf', size: 10, arrayBuffer: async () => new ArrayBuffer(8) })
    h.i = 0
    const top = PdfAnnotate({ onCreated: () => {} }) as any
    find(top, (e) => e.type === 'input' && e.props.type === 'file').props.onChange({
      target: { files: [...Array.from({ length: 13 }, (_, i) => pdfFile(i)), { name: 'notes.docx', type: '', size: 10 }], value: '' } })
    h.i = 0
    const again = PdfAnnotate({ onCreated: () => {} }) as any
    const note = find(again, (e) => e.type === Note && /At most 10 PDFs/.test(flat(e.props.children)))
    expect(flat(note.props.children)).toMatch(/1 other file was skipped\. At most 10 PDFs at a time; 3 of 13 were not opened/)
  })
})

describe('L13: a name tagged as two kinds counts under both', () => {
  it('highlights, legend counts and the entities CSV include the second kind', async () => {
    const { docTree, pages } = await openPdf()
    expect(h.calls.at(-1)!.body.text).toContain('insulin')
    const titles = all(pages).filter((e) => e.props.className === 'pdfdoc-hl').map((e) => e.props.title)
    expect(titles.filter((t) => t === 'insulin — Chemicals')).toHaveLength(2)    // 'Insulin' (capital) is a different name
    expect(titles.filter((t) => t === 'insulin — Genes / proteins')).toHaveLength(2)
    expect(titles.filter((t) => t === 'TP53 — Genes / proteins')).toHaveLength(1)
    // The viewer's toggles are chips: "Chemicals 2" (mentions), apart from the annotation settings' checkboxes.
    const legend = (label: string) => flat(find(docTree, (e) => e.type === 'button' && String(e.props.className).startsWith('pdfdoc-chip') && flat(e.props.children).includes(label)).props.children)
    expect(legend('Chemicals').trim()).toMatch(/Chemicals 2$/)
    expect(legend('Genes / proteins').trim()).toMatch(/Genes \/ proteins 3$/)
    find(docTree, (e) => e.type === 'button' && flat(e.props.children) === 'CSV').props.onClick()
    // Name, Type, ID, Mentions, Pages, Ambiguous, Link
    expect(h.saved[0]).toContain('insulin,Chemicals,CID_INS,2,1,,')
    expect(h.saved[0]).toContain('insulin,Genes / proteins,ENSP_INS,2,1,,')
  })

  it('hiding genes keeps the chemical highlights', async () => {
    const { docTree } = await openPdf()
    find(docTree, (e) => e.type === 'button' && String(e.props.className).startsWith('pdfdoc-chip') && flat(e.props.children).includes('Genes / proteins')).props.onClick()
    const titles = all((await settle()).pages).filter((e) => e.props.className === 'pdfdoc-hl').map((e) => e.props.title)
    expect(titles).toEqual(['insulin — Chemicals', 'insulin — Chemicals'])
  })
})

describe('L24: genes are saved under the organism used to tag them', () => {
  it('a new organism applies after Annotate again', async () => {
    const { options } = await openPdf()
    expect(h.calls.at(-1)!.body.organismTaxId).toBe(9606)
    find(options, (e) => e.type === OrganismPicker).props.onChange(10090)
    let r = await settle()
    expect(find(r.docTree, (e) => e.type === SaveList).props.organism).toBe(9606)
    expect(find(r.docTree, (e) => e.type === Note && flat(e.props.children).includes('organism used before'))).toBeDefined()
    find(r.options, (e) => e.type === 'button' && flat(e.props.children).startsWith('Annotate again')).props.onClick()
    await settle()
    const c = h.calls.at(-1)!
    expect(c.body.organismTaxId).toBe(10090)
    c.resolve({ entities: ENTITIES.map((e) => ({ ...e, id: `${e.id}_mm` })) })
    r = await settle()
    expect(find(r.docTree, (e) => e.type === SaveList).props.organism).toBe(10090)
    expect(find(r.docTree, (e) => e.type === Note && flat(e.props.children).includes('Annotate again'))).toBeUndefined()
  })
})
