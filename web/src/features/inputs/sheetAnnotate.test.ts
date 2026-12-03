import { beforeEach, describe, expect, it, vi } from 'vitest'

// SheetAnnotate without a DOM, as in fixl-text-fetch-pdf.test.ts: React's hooks are a tiny store
// (effects run when their dependencies change) and the components are called as functions.
const h = vi.hoisted(() => ({ slots: [] as unknown[], i: 0, fx: [] as (() => void)[], saved: [] as string[],
  xrefs: undefined as unknown, calls: [] as { path: string; body: any; resolve: (v: unknown) => void }[] }))

vi.mock('react', async (orig) => {
  const actual = await orig<typeof import('react')>()
  const slot = (init: () => unknown) => { const k = h.i++; if (!(k in h.slots)) h.slots[k] = init(); return k }
  return {
    ...actual,
    useState: (init: unknown) => {
      const k = slot(() => (typeof init === 'function' ? (init as () => unknown)() : init))
      return [h.slots[k], (v: unknown) => { h.slots[k] = typeof v === 'function' ? (v as (c: unknown) => unknown)(h.slots[k]) : v }]
    },
    useRef: (init: unknown) => h.slots[slot(() => ({ current: init ?? null }))],
    useMemo: (f: () => unknown) => { h.i++; return f() },
    useEffect: (f: () => void, deps?: unknown[]) => {
      const k = h.i++, prev = h.slots[k] as unknown[] | undefined
      if (!(k in h.slots) || !deps || deps.some((d, j) => !Object.is(d, prev?.[j]))) { h.slots[k] = deps; h.fx.push(f) }
    },
  }
})
vi.mock('@tanstack/react-query', () => ({ useQuery: () => ({ data: h.xrefs, isFetching: false, isPending: !h.xrefs, error: null }) }))
vi.mock('../../api/client', () => ({
  api: (path: string, opts: { body: any }) => new Promise((resolve) => { h.calls.push({ path, body: opts.body, resolve }) }),
  saveText: (text: string) => { h.saved.push(text) },
}))
vi.mock('../../components/ui', () => ({ BusyBar: () => null, ErrorNote: () => null, Note: () => null, OrganismPicker: () => null, Segmented: () => null }))
vi.mock('./InputModal', () => ({ SaveList: () => null }))

const { SheetAnnotate } = await import('./SheetAnnotate')
const { SaveList } = await import('./InputModal')

const all = (n: any, out: any[] = []): any[] => {
  if (Array.isArray(n)) n.forEach((c) => all(c, out))
  else if (n && typeof n === 'object' && 'props' in n) { out.push(n); all(n.props.children, out) }
  return out
}
const find = (tree: any, ok: (e: any) => boolean) => all(tree).find(ok)
const flat = (c: any): string => (Array.isArray(c) ? c.map(flat).join('') : c == null || typeof c === 'boolean' ? '' : typeof c === 'object' ? flat(c.props?.children) : String(c))
const flush = async () => { for (let k = 0; k < 5; k++) await new Promise((r) => setTimeout(r, 0)) }
const part = (tree: any, name: string, at: number) => {
  const e = find(tree, (x) => typeof x.type === 'function' && x.type.name === name)
  if (!e) return null
  h.i = at; return e.type(e.props)
}
const cycle = () => {
  h.i = 0
  const top = SheetAnnotate({ onCreated: () => {} }) as any
  const doc = find(top, (e) => typeof e.type === 'function' && 'onOptions' in e.props)
  let tree: any = null
  if (doc) { h.i = 1000; const d = doc.type(doc.props); tree = [d, part(d, 'OptionsRow', 1400), part(d, 'ShowKinds', 1450), part(d, 'EntityTables', 1500)] }
  const fx = h.fx; h.fx = []; fx.forEach((f) => f())
  return { top, tree }
}
const settle = async () => { let r = cycle(); for (let k = 0; k < 8; k++) { await flush(); r = cycle() } return r }
const CSV = 'Gene,Note\nTP53,binds MDM2\n\ninsulin,insulin receptor\n'
const ENTITIES = [
  { name: 'TP53', kind: 'genes', id: 'ENSP_TP53', url: '' },
  { name: 'MDM2', kind: 'genes', id: 'ENSP_MDM2', url: '' },
  { name: 'insulin', kind: 'genes', id: 'ENSP_INS', url: '' },
  { name: 'insulin', kind: 'chemicals', id: 'CID_INS', url: '' },
]
const open = async () => {
  find(cycle().top, (e) => e.type === 'input' && e.props['aria-label'] === 'Spreadsheet files').props.onChange({
    target: { files: [{ name: 'genes.csv', size: CSV.length, arrayBuffer: async () => new TextEncoder().encode(CSV).buffer }], value: '' } })
  await settle()
  h.calls.filter((x) => x.path === '/inputs/textmining/annotate').at(-1)!.resolve({ entities: ENTITIES })
  return settle()
}
const marks = (tree: any) => all(tree).filter((e) => e.type === 'mark').map((e) => `${flat(e.props.children)}:${e.props.style['--hl']}`)

beforeEach(() => { h.slots = []; h.calls = []; h.fx = []; h.saved = []; h.i = 0; h.xrefs = undefined })

describe('From text → Spreadsheet', () => {
  it('sends the cells as text, one line per row with " | " between cells', async () => {
    await open()
    const c = h.calls.find((x) => x.path === '/inputs/textmining/annotate')!
    expect(c.body.text).toBe('Gene | Note\nTP53 | binds MDM2\ninsulin | insulin receptor')
    expect(c.body.organismTaxId).toBe(9606)
  })

  it('highlights names in their cells, coloured by the first shown type, and hides a type', async () => {
    const { tree } = await open()
    expect(marks(tree)).toEqual(['TP53:#2563eb', 'MDM2:#2563eb', 'insulin:#2563eb', 'insulin:#2563eb'])
    find(tree, (e) => e.type === 'button' && String(e.props.className).startsWith('pdfdoc-chip') && flat(e.props.children).includes('Genes / proteins')).props.onClick()
    // insulin is a chemical too: it stays highlighted, in the chemicals' colour
    expect(marks((await settle()).tree)).toEqual(['insulin:#16a34a', 'insulin:#16a34a'])
  })

  it('exports the rows each entity is in, and other IDs once they are known', async () => {
    h.xrefs = new Map([['genes\u0001ENSP_TP53', [{ db: 'NCBI Gene', id: '7157', url: '' }]]])
    const { tree } = await open()
    find(tree, (e) => e.type === 'button' && flat(e.props.children) === 'CSV').props.onClick()
    const csv = h.saved[0].split('\n')
    expect(csv[0]).toBe('Name,Type,ID,NCBI Gene,Mentions,Rows,Ambiguous,Link')
    expect(csv).toContain('TP53,Genes / proteins,ENSP_TP53,7157,1,2,,')
    expect(csv).toContain('insulin,Chemicals,CID_INS,,2,4,,')
    expect(find(tree, (e) => e.type === SaveList).props.meta).toEqual({ method: 'textmining-sheet', source: 'genes.csv' })
  })
})
