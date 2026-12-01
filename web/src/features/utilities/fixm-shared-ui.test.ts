import { QueryClient } from '@tanstack/react-query'
import { describe, expect, it, vi } from 'vitest'

// Plotly and vis-network need a browser; these tests do not draw charts.
vi.mock('../../components/charts', () => ({ Plot: () => null, NetworkGraph: () => null }))
const { forgetListContents } = await import('./QuickActions')

// M91: after an edit that keeps the list's size, the tools must not reuse results for the old IDs.
describe('forgetListContents', () => {
  it('drops the cached annotation, ID list and contents annotation of the edited list only', () => {
    const qc = new QueryClient()
    const set = (k: unknown[]) => qc.setQueryData(k, { rows: ['TP53x'] })
    set(['gene-annotation', 'ws', 'L1', 50]); set(['list-annotations', 'ws', 'L1', 50]); set(['list-ids', 'ws', 'L1'])
    set(['gene-annotation', 'ws', 'L2', 50]); set(['workspace', 'ws'])
    forgetListContents(qc, 'L1')
    expect(qc.getQueryData(['gene-annotation', 'ws', 'L1', 50])).toBeUndefined()
    expect(qc.getQueryData(['list-annotations', 'ws', 'L1', 50])).toBeUndefined()
    expect(qc.getQueryData(['list-ids', 'ws', 'L1'])).toBeUndefined()
    expect(qc.getQueryData(['gene-annotation', 'ws', 'L2', 50])).toBeDefined()
    expect(qc.getQueryData(['workspace', 'ws'])).toBeDefined()
  })
})
