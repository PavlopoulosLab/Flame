import { describe, expect, it, vi } from 'vitest'
import { createElement } from 'react'
import { renderToStaticMarkup } from 'react-dom/server'

// Plotly and the circos view need a browser; these tests do not draw charts.
vi.mock('./charts', () => ({ Plot: () => null, NetworkGraph: () => null }))
vi.mock('./viz', () => ({ CircosBundle: () => null }))
// The export dialog reads its figure from a store; give it one directly (server rendering sees only the initial store).
const exp = vi.hoisted(() => ({ state: { source: null as unknown, seq: 1, plain: false, close: () => {} } }))
vi.mock('../lib/imageExport', async (orig) => ({
  ...(await orig<typeof import('../lib/imageExport')>()),
  useImageExport: (sel: (s: typeof exp.state) => unknown) => sel(exp.state),
}))

const { externalWarnings, ModalPaletteContext } = await import('./ui')
const { ExportImageHost } = await import('./ExportImage')
const { ROBUST_SOURCES, ROBUST_DEFAULT } = await import('../features/analyses/Analyses')
const { traitsSheet } = await import('../pages/Variants')
const { buildXlsx } = await import('../lib/xlsx')

describe('robustness collections (M42)', () => {
  it('offers no KEGG, which MSigDB cannot test', () => {
    expect(ROBUST_SOURCES).not.toContain('KEGG')
    expect(ROBUST_DEFAULT).toEqual(['GO:BP', 'REAC'])
    expect(ROBUST_DEFAULT.every((s) => ROBUST_SOURCES.includes(s))).toBe(true)
  })
})

describe('external viewer notes (M51)', () => {
  it('turns the warnings the viewer returns into text', () => {
    expect(externalWarnings({ warnings: ['Arena3D takes at most 5,000 links, so 12 links were left out.'] })).toEqual(['Arena3D takes at most 5,000 links, so 12 links were left out.'])
    expect(externalWarnings({ warnings: 'One note.' })).toEqual(['One note.'])
    expect(externalWarnings({ warnings: ['', '  '] })).toEqual([])
    expect(externalWarnings({})).toEqual([])
    expect(externalWarnings({ warnings: null })).toEqual([])
  })
})

describe('export dialog size (M101)', () => {
  it('asks the figure for its size with the legend choice, as the saved file does', () => {
    const size = vi.fn((_area: string, legend?: boolean) => ({ w: 400, h: legend === false ? 300 : 360 }))
    exp.state.source = { name: 'fig', size, features: { legend: true }, svg: () => '<svg/>' }
    const html = renderToStaticMarkup(createElement(ModalPaletteContext.Provider, { value: false }, createElement(ExportImageHost)))
    expect(size).toHaveBeenCalledWith('all', true)
    expect(html).toContain('Include the legend and colour bar')
  })
})

describe('Variants Excel export (M88)', () => {
  it('keeps the Traits headers when no variant has a trait', () => {
    const s = traitsSheet([])
    expect(s.columns).toEqual(['Variant', 'Trait', 'Source', 'Risk allele', 'P-value', 'Study'])
    expect(s.rows).toEqual([])
    expect(buildXlsx([s]).length).toBeGreaterThan(0)
    const t = traitsSheet([{ variant: 'rs1', trait: 'Asthma', source: 'GWAS', riskAllele: null, pvalue: 1e-9, study: null }])
    expect(t.rows[0]).toEqual({ Variant: 'rs1', Trait: 'Asthma', Source: 'GWAS', 'Risk allele': '', 'P-value': 1e-9, Study: '' })
  })
})
