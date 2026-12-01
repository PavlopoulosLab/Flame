import { describe, expect, it, vi } from 'vitest'
import { ApiError } from '../../api/client'

const api = vi.fn(async (..._a: unknown[]): Promise<unknown> => ({}))
vi.mock('../../api/client', async (orig) => ({ ...(await orig<typeof import('../../api/client')>()), api: (...a: unknown[]) => api(...a), saveBlob: () => {} }))
const { listsOf, restoreSnapshot, saveShortcutKey } = await import('./Session')

const key = { metaKey: false, ctrlKey: true, key: 's', preventDefault: () => {} }

// L95: Ctrl/⌘+S says when saving failed.
describe('Ctrl/⌘+S', () => {
  it('reports a failed save', async () => {
    api.mockRejectedValueOnce(new ApiError(502, 'The Flame server is busy or restarting. Please try again in a moment.'))
    const onSaved = vi.fn(), onError = vi.fn()
    await saveShortcutKey('wsA', onSaved, onError)(key)
    expect(onSaved).not.toHaveBeenCalled()
    expect(onError).toHaveBeenCalledWith('The Flame server is busy or restarting. Please try again in a moment.')
  })
  it('says nothing went wrong when it worked', async () => {
    api.mockResolvedValueOnce({ format: 'flame-session' })
    const onSaved = vi.fn(), onError = vi.fn()
    vi.stubGlobal('sessionStorage', { length: 0, key: () => null, getItem: () => null })
    await saveShortcutKey('wsA', onSaved, onError)(key)
    vi.unstubAllGlobals()
    expect(api).toHaveBeenLastCalledWith('/workspace/export', { workspace: 'wsA' })
    expect(onSaved).toHaveBeenCalled()
    expect(onError).not.toHaveBeenCalled()
  })
})

// L91: Undo of Clear loads the snapshot back into the workspace it came from.
describe('undo of Clear', () => {
  it('names the workspace the snapshot came from', async () => {
    api.mockResolvedValueOnce({ skipped: [] })
    await restoreSnapshot('wsA', { format: 'flame-session' })
    expect(api).toHaveBeenLastCalledWith('/workspace/import', { body: { format: 'flame-session' }, workspace: 'wsA' })
  })
})

// L90: FLAME_MAX_LISTS=0 means no limit.
describe('list count in the Status tab', () => {
  it('shows no "of 0"', () => {
    expect(listsOf(3, 0)).toBe('3')
    expect(listsOf(3, 10)).toBe('3 of 10')
  })
})
