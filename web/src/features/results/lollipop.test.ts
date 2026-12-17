import { describe, expect, it, vi } from 'vitest'
import type { Term } from '../../api/types'

// Plotly needs a browser; these tests only use the helpers.
vi.mock('../../components/charts', () => ({ Plot: () => null, NetworkGraph: () => null }))
const { lollipopAxis, lollipopColors } = await import('./views')

const term = (o: Partial<Term>) => ({ id: 'x', name: 'x', source: 'KEGG', pvalue: 0.01, log10p: 2, intersection: 5, termSize: 50, geneRatio: 0.1, coverage: 10, foldEnrichment: null, ...o }) as Term

describe('lollipop plot defaults', () => {
  it('sticks follow the dot plot x axis (gene ratio by default, NES for GSEA), or −log10 p when chosen', () => {
    expect(lollipopAxis({}, [term({ foldEnrichment: 4 })])).toBe('geneRatio')
    expect(lollipopAxis({}, [term({ nes: 1.8 })])).toBe('nes')
    expect(lollipopAxis({ xAxis: 'foldEnrichment' }, [term({ foldEnrichment: 4 })])).toBe('foldEnrichment')
    expect(lollipopAxis({ xAxis: 'coverage', lollipopX: 'log10p' }, [term({})])).toBe('log10p')
  })
  it('colours: the dot plot palette, by direction on an up & down figure, or its own choice', () => {
    expect(lollipopColors({}, false)).toBe('OrRd')
    expect(lollipopColors({ palette: 'BlueRed' }, false)).toBe('BlueRed')
    expect(lollipopColors({ palette: 'Viridis' }, true)).toBe('direction')
    expect(lollipopColors({ lollipopColors: 'source' }, true)).toBe('source')
  })
})
