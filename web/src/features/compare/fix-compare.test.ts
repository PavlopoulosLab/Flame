import { describe, expect, it, vi } from 'vitest'
import type { ComparisonData } from '../../api/types'
import { topPanels, topTermsRows } from './TopTerms'

// Plotly needs a browser; these tests only use the data helpers.
vi.mock('../../components/charts', () => ({ Plot: () => null }))

// H23: split Top terms with no term at the "Found by at least" threshold; older servers sent terms: null.
const empty = {
  view: 'top', totalCount: 4, filteredCount: 4, availableSources: ['GO:BP'], activeRunIds: ['a_1', 'b_2', 'c_3'],
  runs: [], minAgreement: 3, panels: [], terms: null,
} as unknown as ComparisonData

describe('top terms with no terms', () => {
  it('gives one empty panel instead of throwing', () => {
    const p = topPanels(empty)
    expect(p).toHaveLength(1)
    expect(p.reduce((n, x) => n + x.terms.length, 0)).toBe(0)
  })
  it('exports an empty table', () => {
    expect(topTermsRows(empty).rows).toEqual([])
  })
})
