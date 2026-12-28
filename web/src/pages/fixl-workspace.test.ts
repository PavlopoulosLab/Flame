import { describe, expect, it, vi } from 'vitest'
import { createElement } from 'react'
import { renderToStaticMarkup } from 'react-dom/server'
import { QueryClient, QueryClientProvider } from '@tanstack/react-query'
import type { AnalyteList } from '../api/types'

const api = vi.fn(async (..._a: unknown[]) => ({}))
vi.mock('../api/client', async (orig) => ({ ...(await orig<typeof import('../api/client')>()), api: (...a: unknown[]) => api(...a), getWorkspaceId: () => 'wsB' }))
// Plotly and vis-network need a browser.
vi.mock('../components/charts', () => ({ Plot: () => null, NetworkGraph: () => null }))
vi.mock('plotly.js-dist-min', () => ({ default: {} }))
const { atListLimit, canCompare, compareHint, deleteRunIn, ListsSection } = await import('./Workspace')

const rail = (n: number, max: number) => {
  const lists = Array.from({ length: n }, (_, i) => ({ id: `l${i}`, name: `List ${i}`, size: 3, ids: [], organismTaxId: 9606, organismName: 'Homo sapiens', meta: {} }) as unknown as AnalyteList)
  const noop = () => {}
  return renderToStaticMarkup(createElement(QueryClientProvider, { client: new QueryClient() },
    createElement(ListsSection, { lists, max, onAdd: noop, onCompare: noop, onRunMany: noop, onRun: noop, onQuick: noop })))
}

// L90: FLAME_MAX_LISTS=0 means no limit, as on the server and on the Input tab.
describe('list limit in the rail', () => {
  it('does not disable "+ Add list" when the limit is 0', () => {
    const html = rail(0, 0)
    expect(html).not.toMatch(/disabled[^>]*>\+ Add list/)
    expect(html).not.toContain('List limit reached')
    expect(html).toContain('<span class="count">0</span>')
    expect(atListLimit(25, 0)).toBe(false)
  })
  it('still stops at a real limit', () => {
    const html = rail(2, 2)
    expect(html).toMatch(/disabled[^>]*>\+ Add list/)
    expect(html).toContain('List limit reached')
    expect(html).toContain('<span class="count">2/2</span>')
    expect(atListLimit(1, 2)).toBe(false)
  })
})

// L91: the delayed delete of a removed run goes to the workspace the run was in.
describe('removing a run', () => {
  it('sends the delete to the workspace it was removed in, not the one open now', async () => {
    api.mockClear()
    await deleteRunIn('wsA', 'gprofiler_3')
    expect(api).toHaveBeenCalledWith('/runs/gprofiler_3', { method: 'DELETE', keepalive: true, workspace: 'wsA' })
  })
})

// L93: filters do not change which runs are compared, so the tooltip must not say they do.
describe('Compare tooltip', () => {
  it('does not promise that the filters narrow the selection', () => {
    expect(compareHint(12)).not.toMatch(/narrow/)
    expect(compareHint(12)).toMatch(/clear the selection and use Select all/)
    expect(compareHint(1)).toBe('Select two or more finished runs to compare them')
    expect(compareHint(3)).toBe('')
  })
})

describe('comparing a run that found nothing', () => {
  it('can be selected, but two of the runs need terms', () => {
    expect(canCompare({ status: 'complete' })).toBe(true)
    expect(canCompare({ status: 'error' })).toBe(false)
    expect(compareHint(3, 1)).toMatch(/At least two/)
    expect(compareHint(3, 2)).toBe('')
  })
})
