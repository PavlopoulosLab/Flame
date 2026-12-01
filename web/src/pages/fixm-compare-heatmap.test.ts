import { describe, expect, it, vi } from 'vitest'

// Plotly needs a browser; these tests only use the data helpers.
vi.mock('../components/charts', () => ({ Plot: () => null, NetworkGraph: () => null }))
vi.mock('../api/client', () => ({ api: () => Promise.resolve(null), getWorkspaceId: () => 'ws1', saveText: () => undefined, API_BASE: '' }))
const { heatmapRowLabels } = await import('./Compare')

// M84: two terms whose names share the first 49 characters became one heatmap row.
describe('comparison heatmap rows', () => {
  const label = (t: { name: string }) => (t.name.length > 50 ? `${t.name.slice(0, 49)}…` : t.name)
  const terms = [
    { id: 'GO:0000122', name: 'negative regulation of transcription by RNA polymerase II', source: 'GO:BP' },
    { id: 'GO:0016480', name: 'negative regulation of transcription by RNA polymerase I', source: 'GO:BP' },
    { id: 'GO:0006915', name: 'apoptotic process', source: 'GO:BP' },
  ]
  it('gives every term its own row', () => {
    const y = heatmapRowLabels(terms, label)
    expect(new Set(y).size).toBe(terms.length)
    expect(y[0]).toContain('GO:0000122')
    expect(y[1]).toContain('GO:0016480')
  })
  it('keeps the plain label when it is unique', () => {
    expect(heatmapRowLabels(terms, label)[2]).toBe('apoptotic process [GO:BP]')
  })
})
