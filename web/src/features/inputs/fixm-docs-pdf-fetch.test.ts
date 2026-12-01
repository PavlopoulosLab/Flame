import { beforeEach, describe, expect, it, vi } from 'vitest'

// M16: 'Annotate variants →' (ClinVar and GWAS) must show a failed request in ErrorNote, not
// drop it as an unhandled rejection. No DOM here: React's hooks are replaced by a tiny store and
// the components are called as functions; their element trees are then searched.
const h = vi.hoisted(() => ({ slots: [] as unknown[], i: 0, calls: [] as { path: string; body: any; resolve: (v: unknown) => void; reject: (e: unknown) => void }[], nav: [] as string[] }))

vi.mock('react', async (orig) => {
  const actual = await orig<typeof import('react')>()
  const slot = (init: () => unknown) => { const k = h.i++; if (!(k in h.slots)) h.slots[k] = init(); return k }
  return {
    ...actual,
    useState: (init: unknown) => {
      const k = slot(() => (typeof init === 'function' ? (init as () => unknown)() : init))
      return [h.slots[k], (v: unknown) => { h.slots[k] = typeof v === 'function' ? (v as (c: unknown) => unknown)(h.slots[k]) : v }]
    },
    useRef: (init: unknown) => h.slots[slot(() => ({ current: init }))],
    useMemo: (f: () => unknown) => { h.i++; return f() },
    useEffect: () => { h.i++ },
  }
})
vi.mock('react-router-dom', () => ({ useNavigate: () => (to: string) => { h.nav.push(to) } }))
vi.mock('../../api/client', () => ({
  api: (path: string, opts: { body: any }) => new Promise((resolve, reject) => { h.calls.push({ path, body: opts.body, resolve, reject }) }),
  getWorkspaceId: () => 'ws1',
}))
vi.mock('../../api/hooks', () => ({ useCreateList: () => ({}) }))
vi.mock('../../components/charts', () => ({ Plot: () => null }))
vi.mock('../../components/ui', () => ({ BusyBar: () => null, CopyButton: () => null, ErrorNote: () => null, Field: () => null, GeneCardsLink: () => null,
  GeneChips: () => null, Modal: () => null, Note: () => null, OrganismPicker: () => null }))
vi.mock('./InputModal', () => ({ SaveList: () => null }))
vi.mock('../../lib/xlsx', () => ({ saveXlsx: () => {} }))

const { FetchInput } = await import('./FetchInput')
const { ErrorNote } = await import('../../components/ui')

const all = (n: any, out: any[] = []): any[] => {
  if (Array.isArray(n)) n.forEach((c) => all(c, out))
  else if (n && typeof n === 'object' && 'props' in n) { out.push(n); all(n.props.children, out) }
  return out
}
const find = (tree: any, ok: (e: any) => boolean) => all(tree).find(ok)
const text = (e: any): string => (Array.isArray(e?.props?.children) ? e.props.children.join('') : String(e?.props?.children ?? ''))
const render = (mode: 'clinvar' | 'disease') => { h.i = 0; return FetchInput({ mode, title: 't', onClose: () => {}, onCreated: () => {} }) as any }
const child = (tree: any, prop: string) => { const el = find(tree, (e) => typeof e.type === 'function' && prop in e.props); h.i = 1000; return el.type(el.props) }
const button = (tree: any, label: string) => find(tree, (e) => e.type === 'button' && text(e).includes(label))
const flush = async () => { for (let k = 0; k < 5; k++) await new Promise((r) => setTimeout(r, 0)) }
const last = (path: string) => [...h.calls].reverse().find((c) => c.path === path)!
const search = async (mode: 'clinvar' | 'disease', answer: unknown) => {
  const tree = render(mode)
  find(tree, (e) => e.type === 'input' && e.props.onChange).props.onChange({ target: { value: 'x' } })
  button(render(mode), 'Search').props.onClick()
  h.calls[h.calls.length - 1].resolve(answer); await flush()
}

beforeEach(() => { h.slots = []; h.calls = []; h.nav = []; h.i = 0 })

describe('M16: annotate-variants errors reach ErrorNote', () => {
  it('ClinVar: a failed /variants call shows an error and does not navigate', async () => {
    await search('clinvar', { genes: [], organismTaxId: 9606, searched: { query: 'x', term: 'x', count: 1 }, variants: [{ uid: '1', accession: 'VCV1', rsid: 'rs1', genes: [], conditions: [] }] })
    const btn = button(child(render('clinvar'), 'data'), 'Annotate variants')
    btn.props.onClick()
    expect(button(child(render('clinvar'), 'data'), 'Annotate variants').props.disabled).toBe(true)   // no second request while one runs
    last('/variants').reject(new Error('Server down')); await flush()
    expect(find(render('clinvar'), (e) => e.type === ErrorNote).props.error).toBeInstanceOf(Error)
    expect(h.nav).toEqual([])
    expect(button(child(render('clinvar'), 'data'), 'Annotate variants').props.disabled).toBe(false)
  })

  it('ClinVar: a successful call opens the variant analysis', async () => {
    await search('clinvar', { genes: [], organismTaxId: 9606, searched: { query: 'x', term: 'x', count: 1 }, variants: [{ uid: '1', accession: 'VCV1', rsid: 'rs1', genes: [], conditions: [] }] })
    button(child(render('clinvar'), 'data'), 'Annotate variants').props.onClick()
    last('/variants').resolve({ id: 'v9' }); await flush()
    expect(h.nav).toEqual(['/w/ws1/variants/v9'])
  })

  it('GWAS: a failed /variants call shows an error, and the name fits 80 characters', async () => {
    const name = 'A very long disease name '.repeat(6)
    await search('disease', { diseases: [{ id: 'EFO_1', name, description: '' }], sets: [] })
    button(child(render('disease'), 'showingGenes'), 'GWAS variants').props.onClick()
    last('/inputs/disease/genes').resolve({ variants: [{ rsid: 'rs1', p: 1e-9, genes: [], study: 'G1', trait: 't' }], genes: [], citation: '', total: 1 }); await flush()
    button(child(render('disease'), 'showingGenes'), 'Annotate variants').props.onClick()
    expect(last('/variants').body.name.length).toBeLessThanOrEqual(80)
    last('/variants').reject(new Error('Server down')); await flush()
    expect(find(render('disease'), (e) => e.type === ErrorNote).props.error).toBeInstanceOf(Error)
    expect(h.nav).toEqual([])
  })
})
