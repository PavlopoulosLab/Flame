import { QueryClient, QueryClientProvider } from '@tanstack/react-query'
import { createElement } from 'react'
import { renderToStaticMarkup } from 'react-dom/server'
import { describe, expect, it, vi } from 'vitest'
import type { AnalyteList } from '../../api/types'

// Plotly and vis-network need a browser; these tests do not draw charts.
vi.mock('../../components/charts', () => ({ Plot: () => null, NetworkGraph: () => null }))
const { Annotate, convertedFormat, ppiBodies } = await import('./QuickActions')

// L101: GeneCards has human genes only.
describe('Annotate symbol links (L101)', () => {
  const render = (taxid: number, symbol: string) => {
    const list = { id: 'L1', name: 'x', size: 1, organismTaxId: taxid, idFormat: 'USERINPUT' } as AnalyteList
    const qc = new QueryClient()
    qc.setQueryData(['gene-annotation', null, 'L1', 1], { rows: [{ input: symbol, status: 'ok', symbol }], source: 'MyGene.info',
      stats: { total: 1, ok: 1, alias: 0, notfound: 0, duplicates: 0, types: [] } })
    return renderToStaticMarkup(createElement(QueryClientProvider, { client: qc }, createElement(Annotate, { list })))
  }
  it('links human symbols to GeneCards', () => {
    expect(render(9606, 'TP53')).toContain('href="https://www.genecards.org/cgi-bin/carddisp.pl?gene=TP53"')
  })
  it('shows mouse and fly symbols without a GeneCards link', () => {
    for (const [taxid, s] of [[10090, 'Trp53'], [7227, 'dpp']] as const) {
      const html = render(taxid, s)
      expect(html).not.toContain('genecards')
      expect(html).toContain(`<td>${s}</td>`)
    }
  })
})

// L99: the saved list takes the format the server converted to, not the dropdown's later value.
describe('convertedFormat (L99)', () => {
  it('uses the format of the run', () => {
    expect(convertedFormat({ targetFormat: 'ENSG', targetLabel: 'Ensembl gene' }, 'UNIPROT_GN_ACC')).toBe('ENSG')
  })
  it('falls back to the dropdown when the server does not say', () => {
    expect(convertedFormat({ targetLabel: 'x' }, 'ENTREZGENE_ACC')).toBe('ENTREZGENE_ACC')
  })
})

// L96: modules and Arena3D use the network as built, not the selects changed afterwards.
describe('ppiBodies (L96)', () => {
  it('sends the built network type and score', () => {
    const b = ppiBodies('L1', { type: 'physical', score: '700' }, 'confidence')
    expect(b.modules).toEqual({ type: 'modules', listId: 'L1', networkType: 'physical', score: 700 })
    expect(b.arena3d).toEqual({ listId: 'L1', networkType: 'physical', networkEdges: 'confidence', score: 700 })
  })
})
