import { beforeEach, describe, expect, it, vi } from 'vitest'

// L22 and L14 (FetchInput). No DOM here: React's hooks are replaced by a tiny store and the
// components are called as functions; their element trees are then searched.
const h = vi.hoisted(() => ({ slots: [] as unknown[], i: 0, calls: [] as { path: string; body: any; resolve: (v: unknown) => void; reject: (e: unknown) => void }[] }))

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
vi.mock('react-router-dom', () => ({ useNavigate: () => () => {} }))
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
const { Note } = await import('../../components/ui')

const all = (n: any, out: any[] = []): any[] => {
  if (Array.isArray(n)) n.forEach((c) => all(c, out))
  else if (n && typeof n === 'object' && 'props' in n) { out.push(n); all(n.props.children, out) }
  return out
}
const find = (tree: any, ok: (e: any) => boolean) => all(tree).find(ok)
const flat = (c: any): string => (Array.isArray(c) ? c.map(flat).join('') : c == null || typeof c === 'boolean' ? '' : typeof c === 'object' ? flat(c.props?.children) : String(c))
const render = (mode: 'disease' | 'geo') => { h.i = 0; return FetchInput({ mode, title: 't', onClose: () => {}, onCreated: () => {} }) as any }
const picker = () => { const el = find(render('disease'), (e) => typeof e.type === 'function' && 'showingGenes' in e.props); h.i = 1000; return el.type(el.props) }
const button = (tree: any, label: string) => find(tree, (e) => e.type === 'button' && flat(e.props.children).includes(label))
const box = (tree: any) => find(tree, (e) => e.type === 'input' && e.props.onKeyDown)
const type = (mode: 'disease' | 'geo', v: string) => box(render(mode)).props.onChange({ target: { value: v } })
const enter = (mode: 'disease' | 'geo') => box(render(mode)).props.onKeyDown({ key: 'Enter' })
const flush = async () => { for (let k = 0; k < 5; k++) await new Promise((r) => setTimeout(r, 0)) }

beforeEach(() => { h.slots = []; h.calls = []; h.i = 0 })

describe('L22: Enter follows the Search button guards', () => {
  it('does nothing on an empty query', () => {
    enter('geo')
    expect(h.calls).toHaveLength(0)
    type('geo', '   '); enter('geo')
    expect(h.calls).toHaveLength(0)
  })

  it('does not start a second search while one runs', async () => {
    type('geo', 'GSE1'); enter('geo')
    expect(h.calls).toHaveLength(1)
    expect(button(render('geo'), 'Search').props.disabled).toBe(true)
    type('geo', 'GSE2'); enter('geo')
    expect(h.calls).toHaveLength(1)
    h.calls[0].resolve({ studies: [] }); await flush()
    enter('geo')
    expect(h.calls).toHaveLength(2)
    expect(h.calls[1].body.query).toBe('GSE2')
  })

  it('does not search a disease with no database ticked', () => {
    type('disease', 'asthma')
    button(render('disease'), 'None').props.onClick()
    expect(button(render('disease'), 'Search').props.disabled).toBe(true)
    enter('disease')
    expect(h.calls).toHaveLength(0)
  })
})

describe('L14: a failed source of a merged disease fetch is reported', () => {
  const searchAndTick = async () => {
    type('disease', 'asthma'); enter('disease')
    h.calls[0].resolve({ diseases: [{ id: 'EFO_1', name: 'Asthma', description: '' }], sets: [{ source: 'disgenet', label: 'DisGeNET', term: 'Asthma set', size: 3 }] }); await flush()
    find(picker(), (e) => e.props['aria-label'] === 'Select Asthma').props.onChange()
    find(picker(), (e) => e.props['aria-label'] === 'Select Asthma set (DisGeNET)').props.onChange()
    button(picker(), 'Get genes of 2 selected').props.onClick()
  }
  const warning = () => find(picker(), (e) => e.type === Note && e.props.kind === 'warning')
  const genes = (g: string[]) => ({ genes: g.map((gene) => ({ gene })), organismTaxId: 9606 })

  it('names the source that failed when another one answered', async () => {
    await searchAndTick()
    h.calls[1].reject(new Error('timeout')); await flush()
    h.calls[2].resolve(genes(['IL13', 'IL4'])); await flush()
    expect(find(render('disease'), (e) => typeof e.type === 'function' && 'r' in e.props).props.r.genes.map((g: any) => g.gene)).toEqual(['IL13', 'IL4'])
    expect(flat(warning().props.children)).toContain('Asthma (Open Targets)')
    expect(flat(warning().props.children)).not.toContain('Asthma set')
  })

  it('shows no warning when every source answered', async () => {
    await searchAndTick()
    h.calls[1].resolve(genes(['IL13'])); await flush()
    h.calls[2].resolve(genes(['IL4'])); await flush()
    expect(warning()).toBeUndefined()
  })
})
