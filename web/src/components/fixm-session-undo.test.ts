import { afterEach, beforeEach, describe, expect, it, vi } from 'vitest'
import { createUndoQueue, PartialUndo, type UndoItem } from './Undo'

const flush = () => new Promise((r) => setTimeout(r, 0))

describe('undo toasts (M87, M92, M93)', () => {
  let shown: UndoItem[] = []
  beforeEach(() => { shown = [] })
  afterEach(() => { vi.useRealTimers() })

  it('commits the oldest toast when a fourth one pushes it out (M87)', () => {
    const q = createUndoQueue((i) => { shown = i })
    const commits: string[] = []
    for (const r of ['a', 'b', 'c', 'd']) q.push(`Removed ${r}.`, () => {}, () => { commits.push(r) })
    expect(commits).toEqual(['a'])
    expect(shown.map((i) => i.message)).toEqual(['Removed b.', 'Removed c.', 'Removed d.'])
  })

  it('runs each undo or commit once, and only once', () => {
    vi.useFakeTimers()
    const q = createUndoQueue((i) => { shown = i })
    const undo = vi.fn(); const commit = vi.fn()
    q.push('Removed a.', undo, commit, 100)
    q.finish(shown[0].id, true); q.finish(shown[0]?.id ?? 1, true)
    vi.advanceTimersByTime(200)
    expect(undo).toHaveBeenCalledTimes(1)
    expect(commit).not.toHaveBeenCalled()
    q.push('Removed b.', undo, commit, 100)
    vi.advanceTimersByTime(200)
    expect(commit).toHaveBeenCalledTimes(1)
  })

  it('commits everything and clears the toasts when the page goes away (M92)', () => {
    vi.useFakeTimers()
    const q = createUndoQueue((i) => { shown = i })
    const commit = vi.fn(); const undo = vi.fn()
    q.push('Removed a.', undo, commit); q.push('Removed b.', undo, commit)
    q.drain()
    expect(commit).toHaveBeenCalledTimes(2)
    expect(shown).toEqual([])
    expect(q.undoLast()).toBe(false)           // nothing left to undo after a back/forward restore
    vi.advanceTimersByTime(20_000)
    expect(commit).toHaveBeenCalledTimes(2)    // and the timers do not commit again
    expect(undo).not.toHaveBeenCalled()
  })

  it('says so when an undo fails (M93)', async () => {
    const q = createUndoQueue((i) => { shown = i })
    q.push('Cleared all lists.', () => Promise.reject(new Error('The session file is larger than the 25 MB limit.')))
    expect(q.undoLast()).toBe(true)
    await flush()
    expect(shown).toHaveLength(1)
    expect(shown[0].info).toBe(true)
    expect(shown[0].message).toMatch(/Undo did not work\. The session file is larger/)
    expect(q.undoLast()).toBe(false)           // a notice has nothing to undo
  })

  it('shows a partial undo as it is, without "did not work"', async () => {
    const q = createUndoQueue((i) => { shown = i })
    q.push('Cleared all lists.', () => Promise.reject(new PartialUndo('Undo brought back only part of the data. 1 item was not restored: Run A.')))
    q.undoLast(); await flush()
    expect(shown[0].info).toBe(true)
    expect(shown[0].message).toBe('Undo brought back only part of the data. 1 item was not restored: Run A.')
  })
})
