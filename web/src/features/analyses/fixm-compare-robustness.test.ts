import { describe, expect, it, vi } from 'vitest'

// Plotly needs a browser; these tests only use the data helpers.
vi.mock('../../components/charts', () => ({ Plot: () => null, NetworkGraph: () => null }))
const { robustCapNote, robustTableNote } = await import('./Analyses')

// M85: the robustness view listed at most 300 of N significant terms and 200 table rows without saying so.
describe('robustness term limits', () => {
  it('says when the list holds fewer terms than are significant', () => {
    expect(robustCapNote(300, 900)).toMatch(/300 most significant of the 900/)
    expect(robustCapNote(120, 120)).toBeNull()
  })
  it('says when the table shows only part of the rows', () => {
    expect(robustTableNote(300)).toMatch(/Showing 200 of 300/)
    expect(robustTableNote(200)).toBeNull()
  })
})
