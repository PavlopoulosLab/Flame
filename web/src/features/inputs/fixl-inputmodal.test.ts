import { describe, expect, it, vi, beforeEach } from 'vitest'

// A tiny hook runtime: each "mount" keeps its own hook slots, runs effects whose dependencies changed
// (cleaning up the previous run first) and renders again while state changes. Components are called as
// plain functions, so a test reads the element tree they return without a DOM.
type Mount = { slots: unknown[]; i: number; effects: (() => void)[]; dirty: boolean }
const H = vi.hoisted(() => ({ cur: null as null | Mount }))
vi.mock('react', async (orig) => {
  const R = await orig<typeof import('react')>()
  const changed = (a?: unknown[], b?: unknown[]) => !a || !b || a.length !== b.length || a.some((x, i) => !Object.is(x, b[i]))
  const slot = <T,>(init: () => T): T => { const m = H.cur!; const k = m.i++; if (!(k in m.slots)) m.slots[k] = init(); return m.slots[k] as T }
  return {
    ...R,
    useState: (v: unknown) => {
      if (!H.cur) return R.useState(v)
      const m = H.cur
      const s = slot(() => {
        const st = { v: typeof v === 'function' ? (v as () => unknown)() : v, set: (x: unknown) => {
          const n = typeof x === 'function' ? (x as (p: unknown) => unknown)(st.v) : x
          if (!Object.is(n, st.v)) { st.v = n; m.dirty = true }
        } }
        return st
      })
      return [s.v, s.set]
    },
    useRef: (v: unknown) => (H.cur ? slot(() => ({ current: v })) : R.useRef(v)),
    useMemo: (fn: () => unknown, deps?: unknown[]) => {
      if (!H.cur) return fn()
      const s = slot(() => ({ deps: undefined as unknown[] | undefined, v: undefined as unknown, done: false }))
      if (!s.done || changed(s.deps, deps)) { s.v = fn(); s.deps = deps; s.done = true }
      return s.v
    },
    useCallback: (fn: unknown) => fn,
    useContext: (c: { _currentValue: unknown }) => c._currentValue,
    useId: () => 'id',
    useEffect: (fn: () => void | (() => void), deps?: unknown[]) => {
      if (!H.cur) return
      const m = H.cur
      const s = slot(() => ({ deps: undefined as unknown[] | undefined, cleanup: undefined as void | (() => void), first: true }))
      if (s.first || changed(s.deps, deps)) {
        s.first = false; s.deps = deps
        m.effects.push(() => { if (s.cleanup) s.cleanup(); s.cleanup = fn() })
      }
    },
  }
})
vi.mock('plotly.js-dist-min', () => ({ default: {} }))
vi.mock('../../components/charts', () => ({ Plot: () => null, NetworkGraph: () => null }))
const limits = vi.hoisted(() => ({ maxIds: 20000, maxRankedIds: 60000 }))
vi.mock('../../api/hooks', () => ({
  useListLimits: () => limits,
  useConfig: () => ({ data: undefined }),
  useCreateList: () => ({ mutate: () => {}, isPending: false, error: null }),
  useDeleteList: () => ({ mutate: () => {}, isPending: false, error: null }),
}))
vi.mock('../../lib/palette', async (orig) => ({ ...(await orig<typeof import('../../lib/palette')>()), usePaletteMode: () => 'flame', usePaletteKey: () => {} }))
vi.mock('../../lib/imageExport', async (orig) => ({ ...(await orig<typeof import('../../lib/imageExport')>()), usePlainSelection: <T,>(s: T) => s }))
// The API: each test sets a handler per path; every call is recorded.
const net = vi.hoisted(() => ({ calls: [] as { path: string; body: unknown }[], handlers: {} as Record<string, (body: unknown) => Promise<unknown>> }))
vi.mock('../../api/client', async (orig) => ({
  ...(await orig<typeof import('../../api/client')>()),
  api: (path: string, opts?: { body?: unknown }) => {
    net.calls.push({ path, body: opts?.body })
    const h = net.handlers[path]
    return h ? h(opts?.body) : new Promise(() => {})
  },
  saveText: () => {},
}))

const { createElement } = await import('react')
const { renderToStaticMarkup } = await import('react-dom/server')
const M = await import('./InputModal')
const { ErrorNote, OrganismPicker } = await import('../../components/ui')
const { Plot } = await import('../../components/charts')

type El = { type: unknown; props: Record<string, unknown> & { children?: unknown } }
const isEl = (n: unknown): n is El => !!n && typeof n === 'object' && 'props' in n && 'type' in n
function* walk(n: unknown): Generator<El> {
  if (Array.isArray(n)) { for (const x of n) yield* walk(x); return }
  if (!isEl(n)) return
  yield n
  for (const [k, v] of Object.entries(n.props)) if (k === 'children' || isEl(v)) yield* walk(v)
}
const all = (tree: unknown, test: (e: El) => boolean) => [...walk(tree)].filter(test)
const one = (tree: unknown, test: (e: El) => boolean) => { const f = all(tree, test); if (!f.length) throw new Error('element not found'); return f[0] }
const text = (n: unknown): string => typeof n === 'string' || typeof n === 'number' ? String(n) : Array.isArray(n) ? n.map(text).join('') : isEl(n) ? text(n.props.children) : ''
const named = (name: string) => (e: El) => typeof e.type === 'function' && (e.type as { name: string }).name === name
const button = (label: string) => (e: El) => e.type === 'button' && text(e.props.children) === label

function mount<P>(C: (p: P) => unknown, props: P) {
  const m: Mount & { tree: unknown; props: P } = { slots: [], i: 0, effects: [], dirty: false, tree: null, props }
  const render = () => {
    for (let n = 0; n < 50; n++) {
      H.cur = m; m.i = 0; m.effects = []; m.dirty = false
      try { m.tree = C(m.props) } finally { H.cur = null }
      m.effects.forEach((f) => f())
      if (!m.dirty) return m.tree
    }
    throw new Error('renders do not settle')
  }
  render()
  return { m, render, get tree() { return m.tree } }
}
const flush = async () => { for (let i = 0; i < 5; i++) await new Promise((r) => setTimeout(r, 0)) }
// Let replies arrive and render after each, until requests started by those renders have answered too.
const settle = async (x: { render: () => unknown }) => { for (let i = 0; i < 5; i++) { await flush(); x.render() } }
const deferred = <T,>() => { let resolve!: (v: T) => void; let reject!: (e: unknown) => void; const p = new Promise<T>((a, b) => { resolve = a; reject = b }); return { p, resolve, reject } }
// The dialog body of an input kind (InputModal -> PaletteScope -> Provider -> InputModalBody -> component).
type AnyProps = Record<string, unknown>
const kindComponent = (props: AnyProps) => {
  const outer = M.InputModal({ lists: [], onClose: () => {}, onCreated: () => {}, ...props } as never) as El
  const body = (outer.props.children as El).props.children as El
  const el = (body.type as (p: AnyProps) => El)(body.props)
  return { C: el.type as (p: AnyProps) => unknown, props: el.props }
}
const open = (props: AnyProps) => { const k = kindComponent(props); return mount(k.C, k.props) }
const L = (id: string, organismTaxId = 9606) => ({ id, name: id, size: 3, organismTaxId, idFormat: 'SYMBOL', analyteType: 'GENE' })

beforeEach(() => { net.calls = []; net.handlers = {}; limits.maxIds = 20000 })

// ---- L2, L5: volcano / 2D table ----
const TABLE = 'gene\tlogFC\tpval\nA\t2\t0.001\nB\t-2\t0.002\n'
const prepared = { rowCount: 2, columns: { all: ['gene', 'logFC', 'pval'], numeric: ['logFC', 'pval'] }, defaults: { id: 'gene', logfc: 'logFC', pvalue: 'pval' } }
const volcanoPoints = (n: number) => ({ plotted: n, total: n, points: Array.from({ length: n }, (_, i) => ({ pointId: `p${i}`, id: `G${i}`, logfc: 2, pvalue: 0.001, negLog10p: 3, status: 'up' })) })
async function drawnVolcano(n: number) {
  net.handlers['/inputs/table/prepare'] = () => Promise.resolve(prepared)
  net.handlers['/inputs/volcano/points'] = () => Promise.resolve(volcanoPoints(n))
  const v = open({ kind: 'volcano', initialText: TABLE, initialFileName: 't.tsv' })
  await settle(v)
  ;(one(v.tree, button('Draw plot')).props.onClick as () => void)()
  await settle(v)
  ;(one(v.tree, (e) => e.type === Plot).props.onSelect as (ids: string[], add: boolean) => void)(volcanoPoints(n).points.map((p) => p.pointId), false)
  v.render()
  return v
}
const caption = (tree: unknown) => text(one(tree, (e) => e.type === 'p' && text(e.props.children).startsWith('Plotted')).props.children)

describe('volcano selection note uses the real list limit (L2)', () => {
  it('says nothing about a 3,000 cap for 5,000 genes', async () => {
    const v = await drawnVolcano(5000)
    expect(caption(v.tree)).toContain('5000 genes selected')
    expect(caption(v.tree)).not.toMatch(/at most/)
  })
  it('names the configured limit when the selection is larger', async () => {
    limits.maxIds = 4000
    const v = await drawnVolcano(5000)
    expect(caption(v.tree)).toContain('(a list holds at most 4,000 IDs)')
  })
})

describe('a table that fails to prepare clears the old plot (L5)', () => {
  it('drops the plot, the selection and the save row', async () => {
    const v = await drawnVolcano(20)
    expect(all(v.tree, named('SaveList')).length).toBe(1)
    ;(one(v.tree, button('Replace table')).props.onClick as () => void)()
    v.render()
    net.handlers['/inputs/table/prepare'] = () => Promise.reject(new Error('The table needs at least two numeric columns.'))
    ;(one(v.tree, named('FileDrop')).props.onText as (t: string, n: string) => void)('gene\nA\n', 'bad.csv')
    await settle(v)
    expect(all(v.tree, (e) => e.type === ErrorNote && !!e.props.error).length).toBe(1)
    expect(all(v.tree, (e) => e.type === Plot)).toEqual([])
    expect(all(v.tree, named('SaveList'))).toEqual([])
    expect(all(v.tree, named('UpDownFromVolcano'))).toEqual([])
  })
})

// ---- L4: paste box ----
describe('the size error goes when the paste box is emptied (L4)', () => {
  it('clears the error with the text', () => {
    const u = open({ kind: 'upload' })
    const box = () => one(u.tree, (e) => e.type === 'textarea').props.onChange as (e: { target: { value: string } }) => void
    box()({ target: { value: 'A\n'.repeat(600 * 1024) } })
    u.render()
    const errs = () => all(u.tree, (e) => e.type === ErrorNote && !!e.props.error)
    expect(errs().length).toBe(1)
    expect((errs()[0].props.error as Error).message).toMatch(/the limit is 1 MB/)
    box()({ target: { value: '' } })
    u.render()
    expect(errs()).toEqual([])
  })
})

// ---- L8: example loading errors ----
describe('a failed example says so (L8)', () => {
  it('shows the error instead of nothing, with no unhandled rejection', async () => {
    net.handlers['/inputs/examples/snps'] = () => Promise.reject(new Error('The example could not be prepared: no file.'))
    const s = open({ kind: 'snps', example: true })
    await settle(s)
    const src = one(s.tree, named('ExampleSource'))
    expect(src.props.loading).toBe(false)
    expect((src.props.error as Error).message).toBe('The example could not be prepared: no file.')
    const html = renderToStaticMarkup(createElement(src.type as never, src.props as never))
    expect(html).toContain('role="alert"')
    expect(html).toContain('The example could not be prepared: no file.')
  })
  it('shows the error of the example the user asked for last', async () => {
    net.handlers['/inputs/examples/volcano_airway'] = () => Promise.reject(new Error('Airway example failed.'))
    net.handlers['/inputs/examples/volcano'] = () => Promise.resolve({ text: TABLE, fileName: 'liver.tsv', source: 'Liver' })
    const v = open({ kind: 'volcano' })
    ;(one(v.tree, button('Example: dexamethasone (airway)')).props.onClick as () => void)()
    await settle(v)
    expect((one(v.tree, named('ExampleSource')).props.error as Error).message).toBe('Airway example failed.')
    ;(one(v.tree, button('Load example: liver tumour vs normal')).props.onClick as () => void)()
    await settle(v)
    const src = one(v.tree, named('ExampleSource'))
    expect(src.props.error).toBeNull()
    expect(src.props.text).toBe('Liver')
  })
  it('expression: a loaded survival example replaces the failed expression example, and a new failure shows again', async () => {
    net.handlers['/inputs/examples/expression'] = () => Promise.reject(new Error('Expression example failed.'))
    net.handlers['/inputs/examples/survival'] = () => Promise.resolve({ text: 'gene\ts1\nTP53\t1\n', fileName: 'lihc.tsv', clinical: 'sample\ttime\tstatus\ns1\t10\t1\n', clinicalFileName: 'clin.tsv', source: 'TCGA LIHC' })
    const e = open({ kind: 'expression', example: true })
    await settle(e)
    expect((one(e.tree, named('ExampleSource')).props.error as Error).message).toBe('Expression example failed.')
    ;(one(e.tree, button('Survival example')).props.onClick as () => void)()
    await settle(e)
    let src = one(e.tree, named('ExampleSource'))
    expect(src.props.error).toBeNull()
    expect(src.props.text).toBe('TCGA LIHC')
    expect(renderToStaticMarkup(createElement(src.type as never, src.props as never))).toContain('TCGA LIHC')
    // Back to the plain view: clicking "Load example" again shows its own failure, not the old survival source.
    ;(one(e.tree, button('← Other analyses of an expression table')).props.onClick as () => void)(); e.render()
    ;(one(e.tree, button('Load example')).props.onClick as () => void)()
    await settle(e)
    src = one(e.tree, named('ExampleSource'))
    expect((src.props.error as Error).message).toBe('Expression example failed.')
  })
})

// ---- L3: miRNA example ----
const mirnaRes = (genes: string[]) => ({ organismTaxId: 9606, orthology: false, source: 'miRDB', totalTargets: genes.length, minMirnas: 1,
  mirnas: [{ input: 'hsa-miR-21-5p', matched: ['hsa-miR-21-5p'], targets: genes.length }], unmatched: [], genes: genes.map((g) => ({ gene: g, mirnas: ['hsa-miR-21-5p'], count: 1 })) })
describe('miRNA example searches once (L3)', () => {
  it('does not search again on every edit of the box', async () => {
    net.handlers['/inputs/examples/mirna'] = () => Promise.resolve({ text: 'hsa-miR-21-5p', source: 'Example' })
    net.handlers['/inputs/mirna/targets'] = () => Promise.resolve(mirnaRes(['PTEN']))
    const r = open({ kind: 'mirna', example: true })
    await settle(r)
    const searches = () => net.calls.filter((c) => c.path === '/inputs/mirna/targets')
    expect(searches().length).toBe(1)
    expect(searches()[0].body).toEqual({ text: 'hsa-miR-21-5p', organismTaxId: 9606 })
    const box = one(r.tree, (e) => e.type === 'textarea').props.onChange as (e: { target: { value: string } }) => void
    for (const t of ['hsa-miR-21-5p\nh', 'hsa-miR-21-5p\nhs', 'hsa-miR-21-5p\nhsa']) { box({ target: { value: t } }); r.render() }
    await settle(r)
    expect(searches().length).toBe(1)
  })
  it('keeps the results of the latest search when an older one answers last', async () => {
    const replies = [deferred<unknown>(), deferred<unknown>()]
    let k = 0
    net.handlers['/inputs/mirna/targets'] = () => replies[k++].p
    const r = open({ kind: 'mirna' })
    ;(one(r.tree, (e) => e.type === 'textarea').props.onChange as (e: { target: { value: string } }) => void)({ target: { value: 'hsa-miR-21-5p' } })
    r.render()
    ;(one(r.tree, button('Find target genes')).props.onClick as () => void)()
    r.render()
    ;(one(r.tree, button('Finding targets…')).props.onClick as () => void)()
    r.render()
    replies[1].resolve(mirnaRes(['NEW']))
    await settle(r)
    replies[0].resolve(mirnaRes(['OLD']))
    await settle(r)
    expect(one(r.tree, named('SaveList')).props.ids).toEqual(['NEW'])
    expect(all(r.tree, button('Find target genes')).length).toBe(1)   // not busy any more
  })
})

describe('miRNA targets: experimentally supported (miREvidence) or predicted (miRDB)', () => {
  const sources = (ev: boolean) => ({ default: ev ? 'mirevidence' : 'mirdb', maxMirnas: 2000, sources: [
    { id: 'mirevidence', label: 'Experimentally supported (miREvidence)', available: ev }, { id: 'mirdb', label: 'Predicted (miRDB)', available: true }] })
  const setup = async (ev: boolean) => {
    net.handlers['/inputs/mirna/sources'] = () => Promise.resolve(sources(ev))
    net.handlers['/inputs/mirna/targets'] = () => Promise.resolve({ ...mirnaRes(['PTEN']), sourceId: ev ? 'mirevidence' : 'mirdb' })
    const r = open({ kind: 'mirna' })
    await settle(r)
    ;(one(r.tree, (e) => e.type === 'textarea').props.onChange as (e: { target: { value: string } }) => void)({ target: { value: 'hsa-miR-21-5p' } })
    r.render()
    return r
  }
  const searches = () => net.calls.filter((c) => c.path === '/inputs/mirna/targets')
  it('with the token on the server: validated targets at strong evidence by default; the evidence level is sent', async () => {
    const r = await setup(true)
    ;(one(r.tree, button('Find target genes')).props.onClick as () => void)()
    await settle(r)
    expect(searches().at(-1)!.body).toEqual({ text: 'hsa-miR-21-5p', organismTaxId: 9606, source: 'mirevidence', evidence: 'strong' })
    // a new evidence level searches again
    ;(one(r.tree, (e) => e.props?.['aria-label'] === 'Evidence level').props.onChange as (e: { target: { value: string } }) => void)({ target: { value: 'all' } })
    await settle(r)
    expect(searches().at(-1)!.body).toMatchObject({ source: 'mirevidence', evidence: 'all' })
  })
  it('without it: miRDB, no evidence level, and miREvidence offered as not set up', async () => {
    const r = await setup(false)
    ;(one(r.tree, button('Find target genes')).props.onClick as () => void)()
    await settle(r)
    expect(searches().at(-1)!.body).toEqual({ text: 'hsa-miR-21-5p', organismTaxId: 9606, source: 'mirdb' })
    expect(all(r.tree, (e) => e.props?.['aria-label'] === 'Evidence level').length).toBe(0)
    const opt = all(r.tree, (e) => e.type === 'option' && e.props.value === 'mirevidence')[0]
    expect(opt.props.disabled).toBe(true)
  })
})

// ---- L7: text mining organism ----
describe('text-mining IDs keep the organism they were found for (L7)', () => {
  const rows = { rows: [{ id: '9606.ENSP00000269305', name: 'TP53' }], organismTaxId: 9606 }
  const setup = () => {
    const t = open({ kind: 'textmining' })
    ;(one(t.tree, (e) => e.type === 'textarea').props.onChange as (e: { target: { value: string } }) => void)({ target: { value: 'TP53 is mutated.' } })
    t.render()
    return t
  }
  const pick = (tree: unknown, taxid: number) => (one(tree, (e) => e.type === OrganismPicker).props.onChange as (t: number) => void)(taxid)
  it('drops the results when the organism changes after extraction', async () => {
    net.handlers['/inputs/textmining/extract'] = () => Promise.resolve(rows)
    const t = setup()
    ;(one(t.tree, button('Find genes')).props.onClick as () => void)()
    await settle(t)
    expect(one(t.tree, named('SaveList')).props.organism).toBe(9606)
    pick(t.tree, 10090); t.render()
    expect(all(t.tree, named('SaveList'))).toEqual([])
  })
  it('saves a reply that arrives after the change under the organism it was found for', async () => {
    const reply = deferred<unknown>()
    net.handlers['/inputs/textmining/extract'] = () => reply.p
    const t = setup()
    ;(one(t.tree, button('Find genes')).props.onClick as () => void)()
    t.render()
    pick(t.tree, 10090); t.render()
    reply.resolve(rows)
    await settle(t)
    expect(one(t.tree, named('SaveList')).props.organism).toBe(9606)
  })
})

// ---- From text: switching Source keeps the PDF and CSV tabs (and their running annotations) ----
describe('From text keeps every source mounted when Source changes', () => {
  const boxOf = (tree: unknown, C: string) => {
    const box = one(tree, (e) => e.type === 'div' && all(e.props.children, named(C)).length > 0 && !!e.props.style)
    return (box.props.style as { display: string }).display
  }
  it('hides the inactive sources instead of unmounting them', () => {
    const t = open({ kind: 'textmining' })
    const pdf = one(t.tree, named('PdfAnnotate')), sheet = one(t.tree, named('SheetAnnotate'))
    expect([boxOf(t.tree, 'PdfAnnotate'), boxOf(t.tree, 'SheetAnnotate')]).toEqual(['none', 'none'])
    const source = one(t.tree, named('Segmented'))
    ;(source.props.onChange as (v: string) => void)('sheet'); t.render()
    expect([boxOf(t.tree, 'PdfAnnotate'), boxOf(t.tree, 'SheetAnnotate')]).toEqual(['none', 'contents'])
    ;(one(t.tree, named('Segmented')).props.onChange as (v: string) => void)('pdf'); t.render()
    expect([boxOf(t.tree, 'PdfAnnotate'), boxOf(t.tree, 'SheetAnnotate')]).toEqual(['contents', 'none'])
    ;(one(t.tree, named('Segmented')).props.onChange as (v: string) => void)('text'); t.render()
    // the same components stay in the tree in every mode (React keeps their state, tabs and requests)
    expect(one(t.tree, named('PdfAnnotate')).type).toBe(pdf.type)
    expect(one(t.tree, named('SheetAnnotate')).type).toBe(sheet.type)
    expect(one(t.tree, (e) => e.type === 'textarea')).toBeTruthy()
  })
})

// ---- L9, L18, L19: Combine lists (UpSet) ----
const upsetRes = { mode: 'distinct', modeLabel: 'Only in', organismTaxId: 9606, idFormat: 'SYMBOL', sets: [{ name: 'A', size: 3 }, { name: 'B', size: 2 }],
  combinations: [{ id: 'c1', label: 'A only', sourceNames: ['A'], degree: 1, count: 2, ids: ['X', 'Y'] }, { id: 'c2', label: 'A ∩ B', sourceNames: ['A', 'B'], degree: 2, count: 1, ids: ['Z'] }] }
describe('UpSet bars have names (L9)', () => {
  it('labels each bar with its combination and count', async () => {
    net.handlers['/inputs/upset'] = () => Promise.resolve(upsetRes)
    const u = open({ kind: 'upset', lists: [L('A'), L('B')] })
    await settle(u)
    const bars = all(u.tree, (e) => e.type === 'button' && 'aria-pressed' in e.props)
    expect(bars.map((b) => b.props['aria-label'])).toEqual(['A only: 2 IDs', 'A ∩ B: 1 ID'])
  })
})

describe('captions around buttons or checkboxes are not <label>s (L18)', () => {
  const html = (e: El) => renderToStaticMarkup(createElement(e.type as never, e.props as never))
  it('UpSet "Each bar shows" is a group, so clicking it does not press "Only in"', async () => {
    net.handlers['/inputs/upset'] = () => Promise.resolve(upsetRes)
    const u = open({ kind: 'upset', lists: [L('A'), L('B')] })
    await settle(u)
    const out = html(one(u.tree, (e) => e.props.label === 'Each bar shows'))
    expect(out).toMatch(/^<div class="field" role="group" aria-label="Each bar shows">/)
    expect(out).not.toContain('<label')
    expect(out).toContain('Only in')
  })
  it('FieldGroup keeps the Field look and the hint', () => {
    const out = renderToStaticMarkup(createElement(M.FieldGroup, { label: 'Methods', hint: 'Pick one or more', children: createElement('input', { type: 'checkbox' }) }))
    expect(out).toBe('<div class="field" role="group" aria-label="Methods"><span class="field-label">Methods</span><input type="checkbox"/><span class="field-hint">Pick one or more</span></div>')
  })
})

describe('UpSet opens on two compatible lists (L19)', () => {
  it('skips a newest list that has no partner', async () => {
    net.handlers['/inputs/upset'] = () => Promise.resolve(upsetRes)
    open({ kind: 'upset', lists: [L('M', 10090), L('H1'), L('H2')] })
    await flush()
    expect(net.calls.filter((c) => c.path === '/inputs/upset').map((c) => (c.body as { listIds: string[] }).listIds)).toEqual([['H1', 'H2']])
  })
  it('asks for lists instead of sending two the server would refuse', async () => {
    const u = open({ kind: 'upset', lists: [L('M', 10090), L('H1')] })
    await settle(u)
    expect(net.calls.filter((c) => c.path === '/inputs/upset')).toEqual([])
    expect(all(u.tree, (e) => e.type === 'p' && text(e.props.children) === 'Select at least two lists.').length).toBe(1)
  })
  it('upsetAutoPick looks past the newest list', () => {
    expect(M.upsetAutoPick([L('M', 10090), L('H1'), L('H2')], 0, false)).toEqual(['H1', 'H2'])
    expect(M.upsetAutoPick([L('M', 10090), L('H1')], 0, false)).toBeNull()
  })
})

// ---- L6, L18, L20, L21: expression views ----
const EXPR = 'gene\ta1\ta2\tb1\tb2\nTP53\t1\t2\t3\t4\n'
const overview = { samples: ['a1', 'a2', 'b1', 'b2'], logged: true, totalGenes: 1, shownGenes: 1, dropped: 0, genes: [], heatmap: { genes: [], clusters: [], z: [] }, clusterSizes: {}, variance: [60, 20] }
async function expression(initialView?: string) {
  net.handlers['/inputs/examples/expression'] = () => Promise.resolve({ text: EXPR, fileName: 'e.tsv', source: 'Example' })
  net.handlers['/inputs/expression/overview'] = () => Promise.resolve(overview)
  const e = open({ kind: 'expression', example: true, initialView })
  await settle(e)
  return e
}
const view = (e: { tree: unknown; render: () => unknown }, v: string) => { (one(e.tree, (x) => x.props.label === 'View').props.onChange as (v: string) => void)(v); e.render() }
const child = (tree: unknown, name: string) => { const el = one(tree, named(name)); return mount(el.type as (p: AnyProps) => unknown, el.props) }

describe('pathway activity shows the organism (L6)', () => {
  it('has an organism picker that changes what is scored', async () => {
    const e = await expression('activity')
    let pa = child(e.tree, 'PathwayActivity')
    const picker = one(pa.tree, (x) => x.type === OrganismPicker)
    expect(picker.props.value).toBe(9606)
    ;(picker.props.onChange as (t: number) => void)(10090)
    e.render()
    pa = child(e.tree, 'PathwayActivity')
    expect(one(pa.tree, (x) => x.type === OrganismPicker).props.value).toBe(10090)
    ;(one(pa.tree, button('Score pathways')).props.onClick as () => void)()
    expect((net.calls.find((c) => c.path === '/inputs/expression/activity')!.body as { organismTaxId: number }).organismTaxId).toBe(10090)
  })
  it('says when PROGENy falls back to the human model', async () => {
    const e = await expression('activity')
    ;(one(child(e.tree, 'PathwayActivity').tree, (x) => x.type === OrganismPicker).props.onChange as (t: number) => void)(7955)
    e.render()
    const pa = child(e.tree, 'PathwayActivity')
    const note = () => all(pa.tree, (x) => x.type === 'p' && /models for human and mouse only/.test(text(x.props.children)))
    expect(note()).toEqual([])
    ;(one(pa.tree, (x) => x.type === 'select').props.onChange as (ev: { target: { value: string } }) => void)({ target: { value: 'progeny' } })
    pa.render()
    expect(note().length).toBe(1)
  })
})

describe('pathway heatmap keeps one row per pathway (L21)', () => {
  const a = 'antigen processing and presentation of exogenous peptide antigen via mhc class i'
  const b = 'antigen processing and presentation of exogenous peptide antigen via mhc class ii'
  it('shortRowLabels keeps names apart that cut to the same text', () => {
    const out = M.shortRowLabels([a, b, 'hallmark p53 pathway'])
    expect(new Set(out).size).toBe(3)
    expect(out.map((s) => s.replace(/​/g, ''))).toEqual([`${a.slice(0, 47)}…`, `${a.slice(0, 47)}…`, 'hallmark p53 pathway'])
    expect(out[0]).toBe(`${a.slice(0, 47)}…`)
  })
  it('draws both rows', async () => {
    const e = await expression('activity')
    net.handlers['/inputs/expression/activity'] = () => Promise.resolve({ method: 'ssgsea', citation: 'c', samples: overview.samples, pathways: [a, b], scores: [[1, 2, 3, 4], [4, 3, 2, 1]], totalPathways: 2 })
    const pa = child(e.tree, 'PathwayActivity')
    ;(one(pa.tree, button('Score pathways')).props.onClick as () => void)()
    await settle(pa)
    const trace = (one(pa.tree, (x) => x.type === Plot).props.data as { y: string[]; customdata: string[][] }[])[0]
    expect(new Set(trace.y).size).toBe(2)
    expect(trace.customdata.map((r) => r[0])).toEqual([a, b])
  })
})

describe('correlation "Methods" and boxplot "Groups" captions are groups (L18)', () => {
  const html = (e: El) => renderToStaticMarkup(createElement(e.type as never, e.props as never))
  it('Methods does not wrap the checkboxes in a label', async () => {
    const e = await expression()
    view(e, 'correlation')
    const out = html(one(child(e.tree, 'CorrelationView').tree, (x) => x.props.label === 'Methods'))
    expect(out).toMatch(/^<div class="field" role="group" aria-label="Methods">/)
    expect(out.match(/<label/g)?.length).toBe(3)   // one per checkbox, none around them all
  })
  it('Groups does not wrap the 2/3 buttons in a label', async () => {
    const e = await expression()
    view(e, 'boxplots')
    const out = html(one(child(e.tree, 'BoxplotsView').tree, (x) => x.props.label === 'Groups'))
    expect(out).toMatch(/^<div class="field" role="group" aria-label="Groups">/)
    expect(out).not.toContain('<label')
  })
})

describe('boxplots drop a reply for genes that were cleared (L20)', () => {
  it('does not bring back the removed genes', async () => {
    const e = await expression()
    view(e, 'boxplots')
    const el = one(e.tree, named('BoxplotsView'))
    const setup = { ...(el.props.setup as AnyProps), genes: ['TP53'] }
    const reply = deferred<unknown>()
    net.handlers['/inputs/expression/genes'] = () => reply.p
    const b = mount(el.type as (p: AnyProps) => unknown, { ...el.props, setup })
    expect(net.calls.filter((c) => c.path === '/inputs/expression/genes').length).toBe(1)
    b.m.props = { ...b.m.props, setup: { ...setup, genes: [] } }
    b.render()
    reply.resolve({ samples: overview.samples, groups: { 'Group A': ['a1', 'a2'], 'Group B': ['b1', 'b2'] }, logged: true, missing: [], test: 'parametric', testName: 'Welch t-test',
      genes: [{ gene: 'TP53', values: [1, 2, 3, 4], pvalue: 0.01, means: { 'Group A': 1.5, 'Group B': 3.5 }, pairwise: [{ a: 'Group A', b: 'Group B', log2FC: -2, pvalue: 0.01, padj: 0.01 }] }] })
    await settle(b)
    expect(all(b.tree, (x) => x.type === Plot)).toEqual([])
    expect(all(b.tree, named('Spinner'))).toEqual([])
  })
})
