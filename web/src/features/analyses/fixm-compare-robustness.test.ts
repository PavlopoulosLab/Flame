import { describe, expect, it, vi } from 'vitest'

// Plotly needs a browser; these tests only use the data helpers.
vi.mock('../../components/charts', () => ({ Plot: () => null, NetworkGraph: () => null }))
const { randomBins, robustCapNote, robustTableNote } = await import('./Analyses')

// M85: the robustness view listed at most 300 of N significant terms and 200 table rows without saying so.
describe('robustness term limits', () => {
  it('says when the list holds fewer terms than are significant', () => {
    expect(robustCapNote(300, 900)).toMatch(/300 most significant of the 900/)
    expect(robustCapNote(120, 120)).toBeNull()
  })
  it('keeps the bar of random lists without terms visible beside a list with many', () => {
    expect(randomBins(452, [0, 0, 1])).toEqual({ start: -0.5, end: 462, size: 10 })
    expect(randomBins(7, [0, 0]).size).toBe(1)
  })
  it('says when the table shows only part of the rows', () => {
    expect(robustTableNote(300)).toMatch(/Showing 200 of 300/)
    expect(robustTableNote(200)).toBeNull()
  })
})

describe('where an analysis is started and listed', () => {
  it('puts the robustness check under Input and the others under Regulators & drugs', async () => {
    const { taskSection } = await import('./Analyses')
    expect(taskSection('robustness')).toBe('input')
    for (const t of ['tf', 'kinase', 'drugs', 'modules', 'metabolites']) expect(taskSection(t)).toBe('regulators')
  })
})
