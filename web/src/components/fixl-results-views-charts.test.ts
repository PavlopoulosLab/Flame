import { afterEach, beforeEach, describe, expect, it, vi } from 'vitest'
import type { RenderOptions } from '../lib/imageExport'

// Plotly and vis-network need a browser; these tests only use the SVG and size helpers.
vi.mock('plotly.js-dist-min', () => ({ default: {} }))
vi.mock('vis-network/peer', () => ({ Network: class {} }))
vi.mock('vis-data/peer', () => ({ DataSet: class {} }))
vi.mock('vis-network/styles/vis-network.css', () => ({}))

const { networkExportSize, networkSvg } = await import('./charts')

beforeEach(() => {
  vi.stubGlobal('document', { documentElement: {} })
  vi.stubGlobal('getComputedStyle', () => ({ getPropertyValue: () => '' }))
})
afterEach(() => { vi.unstubAllGlobals() })

const node = (id: string, x: number, y: number) => ({ id, x, y, options: { shape: 'dot', size: 10, color: { background: '#fff', border: '#000' }, font: { color: '#000', size: 12 } } })
/** A stand-in for vis-network's internals: two nodes and the given edges. */
function fakeNet(edges: Record<string, unknown>[]) {
  const a = node('a', 0, 0), b = node('b', 100, 0)
  const es = edges.map((e, i) => ({ id: `e${i}`, from: a, to: b, ...e, options: { width: 1, color: { color: '#999' }, ...(e.options as object) } }))
  return {
    body: { nodes: { a, b }, nodeIndices: ['a', 'b'], edges: Object.fromEntries(es.map((e) => [e.id, e])), edgeIndices: es.map((e) => e.id) },
    getBoundingBox: (id: string) => { const n = id === 'a' ? a : b; return { left: n.x - 10, right: n.x + 10, top: n.y - 10, bottom: n.y + 10 } },
    DOMtoCanvas: (p: { x: number; y: number }) => p,
  }
}
const o: RenderOptions = { scale: 1, area: 'all', legend: true, plain: false, light: false } as RenderOptions
const el = { clientWidth: 600, clientHeight: 400 } as HTMLElement
const svg = (edges: Record<string, unknown>[], title?: string) => networkSvg(fakeNet(edges) as never, el, o, 600, 400, title)
const paths = (s: string) => [...s.matchAll(/<path [^>]*\/>/g)].map((m) => m[0])

// L110: the export size includes the 40 px title band that the raster and SVG draw above a titled network.
describe('network export size', () => {
  it('adds the title band when there is a title', () => {
    expect(networkExportSize(el, 'GO:BP')).toEqual({ w: 600, h: 440 })
    expect(networkExportSize(el)).toEqual({ w: 600, h: 400 })
  })
  it('makes the SVG as tall as that size', () => {
    expect(svg([], 'GO:BP')).toMatch(/<svg [^>]*width="600" height="440"/)
    expect(svg([])).toMatch(/<svg [^>]*width="600" height="400"/)
  })
})

// L114: dashed and cubic Bézier edges keep their look in the SVG.
describe('network SVG edges', () => {
  it('draws cubic Bézier edges through both control points', () => {
    const [p] = paths(svg([{ edgeType: { _getViaCoordinates: () => [{ x: 30, y: 20 }, { x: 70, y: 20 }] } }]))
    expect(p).toContain('d="M0,0 C30,20 70,20 100,0"')
  })
  it('keeps quadratic and straight edges as before', () => {
    const [q, l] = paths(svg([{ edgeType: { _getViaCoordinates: () => ({ x: 50, y: 30 }) } }, {}]))
    expect(q).toContain('d="M0,0 Q50,30 100,0"')
    expect(l).toContain('d="M0,0 L100,0"')
  })
  it('writes a dash pattern for dashed edges, as vis draws them', () => {
    const [t, arr, solid] = paths(svg([{ options: { dashes: true } }, { options: { dashes: [8, 3] } }, { options: { dashes: false } }]))
    expect(t).toContain('stroke-dasharray="5 5"')
    expect(arr).toContain('stroke-dasharray="8 3"')
    expect(solid).not.toContain('stroke-dasharray')
  })
})
