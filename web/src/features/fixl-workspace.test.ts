import { describe, expect, it, vi } from 'vitest'

const api = vi.fn(async (..._a: unknown[]) => ({}))
vi.mock('../api/client', async (orig) => ({ ...(await orig<typeof import('../api/client')>()), api: (...a: unknown[]) => api(...a) }))
const { deleteOwnSet, startingSources } = await import('./NewRunPanel')

// L89: the starting sources are set once. Clear (or unticking the last one) leaves the choice empty.
describe('starting sources', () => {
  const defaults = ['GO:BP', 'KEGG']
  it('fills in the defaults when the config first arrives', () => {
    expect(startingSources(false, [], defaults)).toEqual(defaults)
    expect(startingSources(false, ['REAC'], defaults)).toBeNull()
  })
  it('does not bring them back after Clear', () => {
    expect(startingSources(true, [], defaults)).toBeNull()
  })
})

// L94: the × next to a custom gene-set chip asks first, as the other deletions do.
describe('deleting a custom gene-set collection', () => {
  const s = { id: 'src1', name: 'My signature' }
  it('does nothing when the user says no', () => {
    api.mockClear()
    const ask = vi.fn((_q: string) => false)
    expect(deleteOwnSet(s, () => {}, ask)).toBe(false)
    expect(ask.mock.calls[0][0]).toBe('Delete "My signature" from this workspace? You will need to upload it again.')
    expect(api).not.toHaveBeenCalled()
  })
  it('deletes once confirmed', async () => {
    api.mockClear()
    const done = vi.fn()
    expect(deleteOwnSet(s, done, () => true)).toBe(true)
    expect(api).toHaveBeenCalledWith('/sources/src1', { method: 'DELETE' })
    await new Promise((r) => setTimeout(r, 0))
    expect(done).toHaveBeenCalled()
  })
})
