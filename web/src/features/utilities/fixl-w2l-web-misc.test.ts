import { createElement } from 'react'
import { renderToStaticMarkup } from 'react-dom/server'
import { describe, expect, it, vi } from 'vitest'

// Plotly and vis-network need a browser; these tests do not draw charts.
vi.mock('../../components/charts', () => ({ Plot: () => null, NetworkGraph: () => null }))
const { ModuleSearchStatus } = await import('./QuickActions')
const R = await import('../../pages/Results')

const render = (mod: Parameters<typeof ModuleSearchStatus>[0]['mod']) => renderToStaticMarkup(createElement(ModuleSearchStatus, { mod }))

// Module search: a failed poll (e.g. 404 after the search was removed) shows the error, not a stuck progress bar.
describe('module search status', () => {
  it('shows the query error when polling failed', () => {
    const html = render({ error: new Error('Analysis not found'), data: undefined })
    expect(html).toContain('role="alert"')
    expect(html).toContain('Analysis not found')
  })
  it('shows the error of a failed search', () => {
    const html = render({ error: null, data: { id: 't', type: 'modules', status: 'error', error: 'Too few proteins' } as never })
    expect(html).toContain('Too few proteins')
  })
  it('shows progress while running and nothing when done', () => {
    expect(render({ error: null, data: { id: 't', type: 'modules', status: 'running' } as never })).not.toContain('role="alert"')
    expect(render({ error: null, data: { id: 't', type: 'modules', status: 'complete' } as never })).toBe('')
  })
})

// L85: MSigDB links name MSigDB, whatever the source.
describe('term link provider (L85)', () => {
  const providers = { TRANSFAC: 'TRANSFAC', MIRNA: 'miRBase', 'GO:BP': 'AmiGO' }
  it('names MSigDB for gsea-msigdb.org links', () => {
    expect(R.termLinkProvider('https://www.gsea-msigdb.org/gsea/msigdb/human/geneset/X.html', 'TRANSFAC', providers)).toBe('MSigDB')
    expect(R.termLinkProvider('https://www.gsea-msigdb.org/gsea/msigdb/mouse/geneset/Y.html', 'MIRNA', providers)).toBe('MSigDB')
    expect(R.termLinkProvider('https://www.gsea-msigdb.org/gsea/msigdb/human/geneset/Z.html', 'H', providers)).toBe('MSigDB')
  })
  it('keeps the provider of other links, or a plain fallback', () => {
    expect(R.termLinkProvider('https://amigo.geneontology.org/amigo/term/GO:1', 'GO:BP', providers)).toBe('AmiGO')
    expect(R.termLinkProvider('https://example.org/?u=gsea-msigdb.org/', 'H', providers)).toBe('source database')
    expect(R.termLinkProvider('https://x.org', 'GO:BP', undefined)).toBe('source database')
  })
})
