import { beforeEach, describe, expect, it, vi } from 'vitest'

// L12: when only one source has genes, its tab is shown instead of an empty, hidden 'All sources' tab.
// No DOM here: React's hooks are replaced by a tiny store and the component is called as a function.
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
vi.mock('../../api/client', () => ({
  api: (path: string, opts: { body: any }) => new Promise((resolve, reject) => { h.calls.push({ path, body: opts.body, resolve, reject }) }),
}))
vi.mock('../../components/ui', () => ({ BusyBar: () => null, ErrorNote: () => null, Field: () => null, Modal: () => null, Note: () => null, Segmented: () => null }))
vi.mock('./FetchInput', () => ({ GenePicker: () => null }))

const { NutritionInput } = await import('./NutritionInput')
const { Note } = await import('../../components/ui')
const { GenePicker } = await import('./FetchInput')

const render = () => { h.i = 0; return NutritionInput({ title: 'Nutrition', onClose: () => {}, onCreated: () => {} }) as any }
const all = (n: any, out: any[] = []): any[] => {
  if (Array.isArray(n)) n.forEach((c) => all(c, out))
  else if (n && typeof n === 'object' && 'props' in n) { out.push(n); all(n.props.children, out) }
  return out
}
const find = (tree: any, ok: (e: any) => boolean) => all(tree).find(ok)
const flat = (c: any): string => (Array.isArray(c) ? c.map(flat).join('') : c == null || typeof c === 'boolean' ? '' : typeof c === 'object' ? flat(c.props?.children) : String(c))
const input = (tree: any) => find(tree, (e) => e.type === 'input' && e.props['aria-label'] === 'Nutrient, compound or food')
const flush = async () => { for (let k = 0; k < 5; k++) await new Promise((r) => setTimeout(r, 0)) }
const search = async (genesOf: Record<string, string[]>) => {
  input(render()).props.onChange({ target: { value: 'curcumin' } })
  input(render()).props.onKeyDown({ key: 'Enter' })
  for (const c of h.calls) {
    if (c.path.endsWith('/traits')) c.resolve({ traits: [] })
    else if (genesOf[c.body.source]) c.resolve({ genes: genesOf[c.body.source].map((gene) => ({ gene })), organismTaxId: 9606, term: 'curcumin' })
    else c.reject(new Error(`${c.body.source} did not answer`))
  }
  await flush()
}
const activeTab = (tree: any) => all(tree).filter((e) => e.type === 'span' && /view-tab active/.test(e.props.className ?? '')).map((e) => flat(e.props.children))
const picked = (tree: any) => find(tree, (e) => e.type === GenePicker)?.props.r.genes.map((g: { gene: string }) => g.gene)

beforeEach(() => { h.slots = []; h.calls = [] })

describe('L12: the tab shown after a nutrition search', () => {
  it('one source with genes: that source is shown and marked active', async () => {
    await search({ chembl: ['PTGS2', 'ALOX5'] })
    const tree = render()
    expect(picked(tree)).toEqual(['PTGS2', 'ALOX5'])
    expect(activeTab(tree)).toEqual(['ChEMBL (2)'])
  })

  it('a later source alone also gets its tab', async () => {
    await search({ lincs: ['MYC'] })
    expect(picked(render())).toEqual(['MYC'])
    expect(activeTab(render())).toEqual(['LINCS L1000 (1)'])
  })

  it('two sources with genes: All sources, as before', async () => {
    await search({ chembl: ['PTGS2'], uniprot: ['CYP3A4'] })
    expect(activeTab(render())[0]).toMatch(/^All sources/)
    expect(picked(render())).toEqual(['CYP3A4', 'PTGS2'])
  })

  it('no genes anywhere: the first source and its error are shown', async () => {
    await search({})
    expect(activeTab(render())[0]).toMatch(/^ChEMBL/)
    expect(flat(find(render(), (e) => e.type === Note)?.props.children)).toBe('chembl did not answer')
  })

  it('a tab the user clicks stays', async () => {
    await search({ chembl: ['PTGS2'] })
    find(render(), (e) => e.type === 'button' && flat(e.props.children).startsWith('UniProt')).props.onClick()
    expect(activeTab(render())[0]).toMatch(/^UniProt/)
  })
})
