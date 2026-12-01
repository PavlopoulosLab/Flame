import { afterEach, beforeEach, describe, expect, it, vi } from 'vitest'

// A tiny hook runner (the tests run in node, without a DOM): refs and state live per call
// position, effects run after each render when their deps change, and a state change re-renders.
const h = vi.hoisted(() => ({ slots: [] as unknown[], i: 0, effects: [] as (() => void)[], dirty: false }))
vi.mock('react', () => ({
  useRef: (init: unknown) => { const i = h.i++; if (!(i in h.slots)) h.slots[i] = { current: init }; return h.slots[i] },
  useState: (init: unknown) => {
    const i = h.i++
    if (!(i in h.slots)) { const s: [unknown, (f: unknown) => void] = [init, (f) => { s[0] = typeof f === 'function' ? (f as (x: unknown) => unknown)(s[0]) : f; h.dirty = true }]; h.slots[i] = s }
    return h.slots[i]
  },
  useCallback: (f: unknown) => f,
  useEffect: (f: () => void | (() => void), deps: unknown[]) => {
    const i = h.i++, prev = h.slots[i] as { deps: unknown[]; cleanup?: () => void } | undefined
    if (!prev || deps.some((d, k) => d !== prev.deps[k])) h.effects.push(() => { prev?.cleanup?.(); h.slots[i] = { deps, cleanup: f() ?? undefined } })
  },
}))
// Imported under another name: here it is driven by the runner above, not by React.
const { useHistory: history } = await import('./history')

type Snap = { filter: string; selected: string[] }
function mount(first: Snap) {
  let snap = first
  let out!: ReturnType<typeof history<Snap>>
  const render = () => {
    do { h.dirty = false; h.i = 0; h.effects = []; out = history(snap, apply); h.effects.forEach((e) => e()) } while (h.dirty)
  }
  const apply = (s: Snap) => { snap = s; h.dirty = true }
  render()
  return { set: (s: Snap) => { snap = s; render() }, undo: () => { out.undo(); render() }, redo: () => { out.redo(); render() }, get: () => snap, state: () => out }
}

beforeEach(() => { h.slots = []; vi.useFakeTimers(); vi.setSystemTime(10_000); vi.stubGlobal('window', { addEventListener() {}, removeEventListener() {} }) })
afterEach(() => { vi.useRealTimers(); vi.unstubAllGlobals() })

describe('useHistory (L97)', () => {
  const A = { filter: '', selected: [] }, B = { filter: '', selected: ['GO:1'] }, C = { filter: 'kinase', selected: [] }

  it('records the next edit after select and deselect within the merge time', () => {
    const t = mount(A)
    t.set(B); vi.advanceTimersByTime(100); t.set(A)   // select, then deselect quickly: back where it started
    t.undo()                                           // nothing to undo, and nothing should get stuck
    vi.advanceTimersByTime(2000); t.set(C)             // a real edit
    expect(t.state().canUndo).toBe(true)
    expect(t.state().canRedo).toBe(false)
    t.undo()
    expect(t.get()).toEqual(A)
    t.redo()
    expect(t.get()).toEqual(C)
  })

  it('keeps the step before an edit that came back, and undo still works step by step', () => {
    const t = mount(A)
    t.set(B); vi.advanceTimersByTime(2000)
    t.set(C); vi.advanceTimersByTime(100); t.set(B)    // B to C and back to B leaves no step
    expect(t.state().canUndo).toBe(true)
    t.undo()
    expect(t.get()).toEqual(A)
    expect(t.state().canUndo).toBe(false)
    vi.advanceTimersByTime(2000); t.set(C)
    expect(t.state().canRedo).toBe(false)
    t.undo()
    expect(t.get()).toEqual(A)
  })

  it('still undoes and redoes ordinary edits', () => {
    const t = mount(A)
    t.set(B); vi.advanceTimersByTime(2000); t.set(C)
    t.undo(); expect(t.get()).toEqual(B)
    t.undo(); expect(t.get()).toEqual(A)
    t.redo(); t.redo(); expect(t.get()).toEqual(C)
    expect(t.state().canRedo).toBe(false)
  })
})
