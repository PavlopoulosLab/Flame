import { afterEach, beforeEach, describe, expect, it, vi } from 'vitest'
import { QueryClient } from '@tanstack/react-query'

// The hooks are called outside React: useMutation returns its options, and
// useQueryClient returns a real QueryClient the test can inspect.
const qc = new QueryClient()
vi.mock('@tanstack/react-query', async (importOriginal) => {
  const actual = await importOriginal<typeof import('@tanstack/react-query')>()
  return { ...actual, useMutation: (opts: unknown) => opts, useQueryClient: () => qc, useQuery: vi.fn() }
})

const { api } = await import('./client')
const { useDeleteRun, useUpdateListContents, LIST_CONTENT_CACHES } = await import('./hooks')

type Opts = { mutationFn: (v: never) => Promise<unknown>; onSuccess: (data: unknown, vars: unknown) => unknown }

describe('session client fixes (M91, M92)', () => {
  const fetchMock = vi.fn()
  beforeEach(() => {
    fetchMock.mockReset()
    fetchMock.mockImplementation(async () => new Response('{}', { status: 200 }))
    vi.stubGlobal('fetch', fetchMock)
    qc.clear()
  })
  afterEach(() => { vi.unstubAllGlobals() })

  it('api() passes keepalive to fetch only when asked (M92)', async () => {
    await api('/runs/x', { method: 'DELETE', keepalive: true })
    expect(fetchMock.mock.calls[0][1].keepalive).toBe(true)
    await api('/config')
    expect(fetchMock.mock.calls[1][1].keepalive).toBeUndefined()
  })

  it('useDeleteRun sends the DELETE with keepalive, so it survives a closing page (M92)', async () => {
    const m = useDeleteRun() as unknown as Opts
    await m.mutationFn('abc/1' as never)
    const [url, init] = fetchMock.mock.calls[0]
    expect(url).toMatch(/\/api\/runs\/abc%2F1$/)
    expect(init.method).toBe('DELETE')
    expect(init.keepalive).toBe(true)
  })

  it('useUpdateListContents drops the cached results for that list only (M91)', async () => {
    expect(LIST_CONTENT_CACHES).toEqual(['gene-annotation', 'list-annotations', 'list-ids'])
    for (const name of LIST_CONTENT_CACHES) {
      qc.setQueryData([name, 'ws', 'L1', 5], { old: true })
      qc.setQueryData([name, 'ws', 'L2', 5], { other: true })
    }
    qc.setQueryData(['workspace', 'ws'], { lists: [] })
    const m = useUpdateListContents() as unknown as Opts
    await m.onSuccess({}, { id: 'L1', text: 'A\nB' })
    for (const name of LIST_CONTENT_CACHES) {
      expect(qc.getQueryData([name, 'ws', 'L1', 5])).toBeUndefined()
      expect(qc.getQueryData([name, 'ws', 'L2', 5])).toEqual({ other: true })
    }
    // The workspace query is refreshed, not dropped.
    expect(qc.getQueryData(['workspace', 'ws'])).toEqual({ lists: [] })
    expect(qc.getQueryState(['workspace', 'ws'])?.isInvalidated).toBe(true)
  })
})
