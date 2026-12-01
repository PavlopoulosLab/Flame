import { describe, expect, it, vi } from 'vitest'

// Plotly and vis-network need a browser; these tests only use the URL helper.
vi.mock('../components/charts', () => ({ Plot: () => null, NetworkGraph: () => null }))
vi.mock('plotly.js-dist-min', () => ({ default: {} }))
const { updownOpened } = await import('./Workspace')

// M94: once ?updown= has opened its dialog it must leave the URL, or every tab click reopens the dialog.
describe('updownOpened', () => {
  it('drops updown and shows the Enrichment tab in one update', () => {
    const n = updownOpened(new URLSearchParams('updown=p1&tab=input'))
    expect(n.get('updown')).toBeNull()
    expect(n.get('tab')).toBe('enrich')
  })
  it('a later tab click (copying the URL) does not bring updown back', () => {
    const after = new URLSearchParams(updownOpened(new URLSearchParams('updown=p1')))
    after.set('tab', 'input')
    expect(after.toString()).toBe('tab=input')
  })
})
