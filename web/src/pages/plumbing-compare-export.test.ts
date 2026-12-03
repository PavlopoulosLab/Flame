import { describe, expect, it, vi } from 'vitest'

// Plotly needs a browser; these tests only use the data helpers.
vi.mock('../components/charts', () => ({ Plot: () => null, NetworkGraph: () => null }))
vi.mock('../api/client', () => ({ api: () => Promise.resolve(null), getWorkspaceId: () => 'ws1', saveText: () => undefined, API_BASE: '' }))
const { exportRunLabels } = await import('./Compare')

// The Arena3D / NORMA dialog promised the run titles, while the export sends cleaned names.
describe('export dialog run labels', () => {
  const runs = [
    { id: 'a', label: 'Βήτα κύτταρα', exportLabel: 'gProfiler (3)' },
    { id: 'b', label: 'Up · g:Profiler (1)', exportLabel: 'Up  gProfiler (1)' },
    { id: 'c', label: 'Enrichr (1)', exportLabel: 'Enrichr (1)' },
  ]
  it('shows the names the export will use, for the active runs only', () => {
    expect(exportRunLabels(runs, ['a', 'b', 'c'])).toEqual(['gProfiler (3)', 'Up  gProfiler (1)', 'Enrichr (1)'])
    expect(exportRunLabels(runs, ['c', 'a'])).toEqual(['gProfiler (3)', 'Enrichr (1)'])
  })
  it('falls back to the label when the server sends no export name', () => {
    expect(exportRunLabels([{ id: 'x', label: 'STRING (2)' }], ['x'])).toEqual(['STRING (2)'])
  })
})
