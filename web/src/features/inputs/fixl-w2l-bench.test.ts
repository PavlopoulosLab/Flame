import { describe, expect, it, vi } from 'vitest'
import { createElement } from 'react'
import { renderToStaticMarkup } from 'react-dom/server'
import { benchKeepLoading } from './BenchInput'
import { BenchNormality } from './BenchNormality'

// The components draw with Plotly, which needs a browser.
vi.mock('plotly.js-dist-min', () => ({ default: {} }))

const render = (helper: string, loading: string) => renderToStaticMarkup(createElement(BenchNormality, {
  text: 'Protein\tA 1\tB 1\nAKT\t1\t2\nACTB\t1\t1', fileName: 'w.tsv', groupsBody: null, colors: () => '#000', auto: false,
  onUse: () => {}, helper, loading }))

describe("L55: 'Which test?' checks the values that are analysed", () => {
  it('says that the western ratios are tested on a log2 scale, and fixes the log option', () => {
    const html = render('western', 'ACTB')
    expect(html).toContain('The values tested are the ratios to ACTB, on a log2 scale, as in the analysis.')
    expect(html).toMatch(/<input type="checkbox" disabled="" checked=""\/> Test the log/)
  })
  it('without a normalising row, nothing changes', () => {
    for (const [h, l] of [['none', ''], ['western', ''], ['none', 'ACTB']]) {
      const html = render(h, l)
      expect(html).not.toContain('ratios to')
      expect(html).toMatch(/<input type="checkbox"\/> Test the log/)
    }
  })
  it("'Analyse with this test' keeps the normalising row that was checked", () => {
    expect(benchKeepLoading('western', 'ACTB')).toBe('ACTB')
    expect(benchKeepLoading('western', 'Renilla luciferase (control)')).toBe('Renilla luciferase (control)')
    expect(benchKeepLoading('none', 'ACTB')).toBe('')
    expect(benchKeepLoading('qpcr', '')).toBe('')
  })
})
