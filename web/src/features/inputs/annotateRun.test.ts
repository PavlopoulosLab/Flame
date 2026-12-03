import { afterEach, describe, expect, it, vi } from 'vitest'
import { ANNOTATE_LIMIT_MS, TEXT_FILE_MAX_BYTES, annotateParts, partsNote, tooBig } from './annotateRun'

type E = { id: string }
const key = (e: E) => e.id
/** A tagger stub: each part answers its entities, fails, or never answers (until aborted). */
function tagger(plan: Record<string, E[] | 'fail' | 'hang' | 'fail-once'>) {
  const tries: Record<string, number> = {}
  const ask = vi.fn((text: string, signal: AbortSignal) => {
    tries[text] = (tries[text] ?? 0) + 1
    const p = plan[text]
    if (p === 'fail' || (p === 'fail-once' && tries[text] === 1)) return Promise.reject(new Error(`tagger failed on ${text}`))
    if (p === 'hang') return new Promise<E[]>((_, reject) => signal.addEventListener('abort', () => reject(Object.assign(new Error('aborted'), { name: 'AbortError' }))))
    return Promise.resolve(p === 'fail-once' ? [{ id: `${text}-ok` }] : p)
  })
  return ask
}

afterEach(() => { vi.useRealTimers() })

describe('annotateParts', () => {
  it('merges the entities of all parts', async () => {
    const r = await annotateParts(['a', 'b'], tagger({ a: [{ id: '1' }, { id: '2' }], b: [{ id: '2' }, { id: '3' }] }), key)
    expect(r).toMatchObject({ done: 2, failed: 0, stopped: null })
    expect(r.found.map(key)).toEqual(['1', '2', '3'])
  })

  it('tries a failed part once more, then skips it and keeps the others', async () => {
    const ask = tagger({ a: 'fail-once', b: 'fail', c: [{ id: 'c1' }] })
    const r = await annotateParts(['a', 'b', 'c'], ask, key)
    expect(r.found.map(key)).toEqual(['a-ok', 'c1'])
    expect(r).toMatchObject({ done: 2, failed: 1, stopped: null })
    expect((r.error as Error).message).toBe('tagger failed on b')
    expect(ask).toHaveBeenCalledTimes(5)   // a twice, b twice, c once
    expect(partsNote(r, 3, 'spreadsheet')).toMatch(/^1 of 3 parts of this spreadsheet could not be annotated \(tagger failed on b\)/)
  })

  it('stops after the time limit, cancels the waiting request and keeps what was found', async () => {
    vi.useFakeTimers()
    const ask = tagger({ a: [{ id: '1' }], b: 'hang', c: [{ id: '3' }] })
    const run = annotateParts(['a', 'b', 'c'], ask, key)
    await vi.advanceTimersByTimeAsync(ANNOTATE_LIMIT_MS - 1)
    let settled = false; run.then(() => { settled = true })
    await vi.advanceTimersByTimeAsync(0)
    expect(settled).toBe(false)                  // still waiting just before the limit
    await vi.advanceTimersByTimeAsync(1)
    const r = await run
    expect(r).toMatchObject({ done: 1, failed: 0, stopped: 'time' })
    expect(r.found.map(key)).toEqual(['1'])
    expect(ask).toHaveBeenCalledTimes(2)         // part c is never asked
    expect(partsNote(r, 3, 'PDF')).toMatch(/^Flame stopped waiting for the tagger after 2 minutes: 1 of 3 parts of this PDF were annotated/)
    expect(partsNote(r, 3, 'PDF')).not.toMatch(/cancel/)
  })

  it('stops when the user presses Stop', async () => {
    const stop = new AbortController()
    const run = annotateParts(['a', 'b'], tagger({ a: 'hang', b: [{ id: '2' }] }), key, { signal: stop.signal })
    stop.abort()
    const r = await run
    expect(r).toMatchObject({ done: 0, stopped: 'user' })
    expect(partsNote(r, 2, 'PDF')).toMatch(/^You stopped the annotation after 0 of 2 parts/)
  })

  it('says nothing when every part was annotated', async () => {
    expect(partsNote(await annotateParts(['a'], tagger({ a: [] }), key), 1, 'PDF')).toBeNull()
  })
})

describe('file size limit', () => {
  it('refuses files over 10 MB before they are read', () => {
    expect(TEXT_FILE_MAX_BYTES).toBe(10 * 1024 * 1024)
    expect(tooBig({ name: 'ok.xlsx', size: TEXT_FILE_MAX_BYTES })).toBeNull()
    expect(tooBig({ name: 'big.xlsx', size: 11.5 * 1024 * 1024 })).toBe('big.xlsx is 11.5 MB; files can be at most 10 MB.')
  })
})
