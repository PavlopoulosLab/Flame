import { describe, expect, it, vi } from 'vitest'

// A tiny hook runtime: enough to call Modal as a function twice (a render and a re-render)
// and see which effects React would run again.
const hooks = vi.hoisted(() => ({ slots: [] as unknown[], i: 0, effects: [] as { fn: () => void | (() => void); deps?: unknown[] }[] }))
vi.mock('react', async (importOriginal) => {
  const R = await importOriginal<typeof import('react')>()
  return {
    ...R,
    useRef: (v: unknown) => { const k = hooks.i++; if (!(k in hooks.slots)) hooks.slots[k] = { current: v }; return hooks.slots[k] },
    useId: () => 'id', useContext: () => false,
    useEffect: (fn: () => void | (() => void), deps?: unknown[]) => { hooks.effects.push({ fn, deps }) },
  }
})
// Plotly needs a browser; these tests do not draw charts.
vi.mock('./charts', () => ({ Plot: () => null, NetworkGraph: () => null }))

const { Modal } = await import('./ui')
const { svgSource, upsetCombos } = await import('./viz')

// Returns the focus effect (the one with a dependency list) and runs the others, as React does after every render.
const render = (onClose: () => void) => {
  hooks.i = 0; hooks.effects = []; Modal({ title: 'T', onClose, children: null })
  hooks.effects.filter((e) => !e.deps).forEach((e) => e.fn())
  return hooks.effects.find((e) => e.deps)!
}
// React runs an effect again when its dependency list is missing or any entry changed.
const rerun = (a?: unknown[], b?: unknown[]) => !a || !b || a.length !== b.length || a.some((x, i) => !Object.is(x, b[i]))

// M86: a parent re-render (new inline onClose) must not move the focus out of the field being typed in.
describe('Modal focus effect', () => {
  it('does not run again when the parent passes a new onClose', () => {
    const first = render(() => undefined)
    const second = render(() => undefined)
    expect(rerun(first.deps, second.deps)).toBe(false)
  })
  it('Escape still calls the latest onClose', () => {
    hooks.slots = []
    const first = vi.fn(), latest = vi.fn()
    const eff = render(first)
    render(latest)
    const modal = { focus: vi.fn() }
    ;(hooks.slots[0] as { current: unknown }).current = modal
    let onKey: (e: { key: string }) => void = () => undefined
    vi.stubGlobal('document', {
      activeElement: null, querySelectorAll: () => [modal], querySelector: () => null,
      addEventListener: (_t: string, h: typeof onKey) => { onKey = h }, removeEventListener: () => undefined,
      body: { classList: { add: () => undefined, remove: () => undefined } },
    })
    const cleanup = eff.fn()
    expect(modal.focus).toHaveBeenCalledTimes(1)
    onKey({ key: 'Escape' })
    expect(latest).toHaveBeenCalledTimes(1)
    expect(first).not.toHaveBeenCalled()
    if (typeof cleanup === 'function') cleanup()
    vi.unstubAllGlobals()
  })
})

// M98: bars past the 48 largest are still part of selections and exports.
describe('UpSet combinations', () => {
  // 7 sets, 60 distinct "only in" combinations: combination k has 100 - k items.
  const keys = Array.from({ length: 127 }, (_, m) => Array.from({ length: 7 }, (_, i) => (((m + 1) >> i) & 1 ? '1' : '0')).join('')).slice(0, 60)
  const keyed = keys.flatMap((key, k) => Array.from({ length: 100 - k }, (_, j) => ({ item: `${key}-${j}`, key })))
  it('keeps every combination next to the 48 drawn ones', () => {
    const { all, combos, hidden } = upsetCombos('distinct', keyed, 7, 48)
    expect(combos).toHaveLength(48)
    expect(hidden).toBe(12)
    expect(all).toHaveLength(60)
    expect(all.slice(0, 48)).toEqual(combos)
  })
  it('a union over all bars covers every item', () => {
    const { all } = upsetCombos('distinct', keyed, 7, 48)
    expect(new Set(all.flatMap((c) => c.items)).size).toBe(keyed.length)
  })
})

// M101: with the legend unticked, the size has no legend rows.
describe('svgSource size', () => {
  const svg = {
    getBoundingClientRect: () => ({ width: 200, height: 200 }),
    viewBox: { baseVal: { x: 0, y: 0, width: 100, height: 100 } },
    getBBox: () => ({ x: 0, y: 0, width: 100, height: 100 }),
  } as unknown as SVGSVGElement
  it('adds the legend height only when the legend is drawn', () => {
    const src = svgSource(svg, 'f', { legend: [{ label: 'A', color: '#000' }, { label: 'B', color: '#fff' }] })!
    const plain = svgSource(svg, 'f')!.size('all')
    expect(src.size('all', false)).toEqual(plain)
    expect(src.size('all', true).h).toBeGreaterThan(plain.h)
    expect(src.size('all')).toEqual(src.size('all', true))
  })
})
