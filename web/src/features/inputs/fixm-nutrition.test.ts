import { beforeEach, describe, expect, it, vi } from 'vitest'

// M23: a second search must not start on Enter while one runs, and a superseded search's
// late answers must not reach the newer one. No DOM here: React's hooks are replaced by a
// tiny store and the component is called as a function; its element tree is then searched.
const h = vi.hoisted(() => ({ slots: [] as unknown[], i: 0, calls: [] as { path: string; body: any; resolve: (v: unknown) => void }[] }))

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
vi.mock('../../api/client', () => ({
  api: (path: string, opts: { body: any }) => new Promise((resolve) => { h.calls.push({ path, body: opts.body, resolve }) }),
}))
vi.mock('../../components/ui', () => ({ BusyBar: () => null, ErrorNote: () => null, Field: () => null, Modal: () => null, Note: () => null, Segmented: () => null }))
vi.mock('./FetchInput', () => ({ GenePicker: () => null }))

const { NutritionInput } = await import('./NutritionInput')
const { BusyBar } = await import('../../components/ui')
const { GenePicker } = await import('./FetchInput')

const render = () => { h.i = 0; return NutritionInput({ title: 'Nutrition', onClose: () => {}, onCreated: () => {} }) as any }
const all = (n: any, out: any[] = []): any[] => {
  if (Array.isArray(n)) n.forEach((c) => all(c, out))
  else if (n && typeof n === 'object' && 'props' in n) { out.push(n); all(n.props.children, out) }
  return out
}
const find = (tree: any, ok: (e: any) => boolean) => all(tree).find(ok)
const input = (tree: any) => find(tree, (e) => e.type === 'input' && e.props['aria-label'] === 'Nutrient, compound or food')
const type = (text: string) => input(render()).props.onChange({ target: { value: text } })
const enter = (tree = render()) => input(tree).props.onKeyDown({ key: 'Enter' })
const flush = async () => { for (let k = 0; k < 5; k++) await new Promise((r) => setTimeout(r, 0)) }
const answer = (term: string) => {
  for (const c of h.calls.filter((x) => x.body.term === term))
    c.resolve(c.path.endsWith('/traits') ? { traits: [] } : { genes: [{ gene: `${term}-${c.body.source}` }], organismTaxId: 9606, term, source: c.body.source })
}

beforeEach(() => { h.slots = []; h.calls = [] })

describe('M23: one nutrition search at a time', () => {
  it('Enter while a search runs does not start another', async () => {
    type('curcumin'); enter()
    const n = h.calls.length
    expect(n).toBeGreaterThan(0)
    type('coffee'); enter()
    expect(h.calls.length).toBe(n)
    answer('curcumin'); await flush()
    expect(find(render(), (e) => e.type === BusyBar)).toBeUndefined()
  })

  it('late answers of a superseded search are dropped', async () => {
    type('curcumin')
    const stale = render()                                         // a handler from before the first search (e.g. StrictMode's second effect)
    enter(stale)
    find(stale, (e) => e.type === 'button' && e.props.children === 'coffee').props.onClick()
    answer('coffee'); await flush()
    answer('curcumin'); await flush()
    const genes = find(render(), (e) => e.type === GenePicker).props.r.genes.map((g: { gene: string }) => g.gene)
    expect(genes.length).toBeGreaterThan(1)
    expect(genes.every((g: string) => g.startsWith('coffee-'))).toBe(true)
  })

  it('an older search that ends first does not end the newer one', async () => {
    type('curcumin')
    const stale = render()
    enter(stale)
    find(stale, (e) => e.type === 'button' && e.props.children === 'coffee').props.onClick()
    answer('curcumin'); await flush()
    expect(find(render(), (e) => e.type === BusyBar)).toBeDefined()
    answer('coffee'); await flush()
    expect(find(render(), (e) => e.type === BusyBar)).toBeUndefined()
  })
})
