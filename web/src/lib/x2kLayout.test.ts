import { describe, expect, it, vi } from 'vitest'
import type { RenderOptions } from './imageExport'
import { X2K_COLORS, x2kLayout, x2kRadius, type X2KKind } from './x2kLayout'

// Plotly and vis-network need a browser; the legend tests only use the SVG and size helpers.
vi.mock('plotly.js-dist-min', () => ({ default: {} }))
vi.mock('vis-network/peer', () => ({ Network: class {} }))
vi.mock('vis-data/peer', () => ({ DataSet: class {} }))
vi.mock('vis-network/styles/vis-network.css', () => ({}))

/** A network shaped like an X2K answer: 8 kinases, 40 connecting proteins, 8 factors, 20 genes. */
function sample(withGenes = true) {
  const nodes: { id: string; kind: X2KKind }[] = []
  const add = (k: X2KKind, n: number) => { for (let i = 0; i < n; i++) nodes.push({ id: `${k}${i}`, kind: k }) }
  add('kinase', 8); add('other', 40); add('tf', 8); if (withGenes) add('gene', 20)
  const links: { from: string; to: string }[] = []
  for (let i = 0; i < 40; i++) {
    for (let k = 0; k < 8; k++) if ((i + k) % 3 === 0) links.push({ from: `kinase${k}`, to: `other${i}` })
    links.push({ from: `other${i}`, to: `tf${i % 8}` })
    if (i % 2) links.push({ from: `other${i}`, to: `other${(i + 7) % 40}` })
  }
  if (withGenes) for (let g = 0; g < 20; g++) links.push({ from: `tf${g % 8}`, to: `gene${g}` })
  return { nodes, links }
}
const ys = (pos: Record<string, { y: number }>, nodes: { id: string; kind: X2KKind }[], k: X2KKind) => nodes.filter((n) => n.kind === k).map((n) => pos[n.id].y)
const mean = (v: number[]) => v.reduce((a, b) => a + b, 0) / v.length

describe('X2K layout (ported from the X2K web page)', () => {
  it('puts the kinases above the connecting proteins, and those above the factors', () => {
    const { nodes, links } = sample(false)
    const pos = x2kLayout(nodes, links)
    expect(Math.max(...ys(pos, nodes, 'kinase'))).toBeLessThan(mean(ys(pos, nodes, 'other')))
    expect(Math.min(...ys(pos, nodes, 'tf'))).toBeGreaterThan(mean(ys(pos, nodes, 'other')))
  })
  it('puts the genes of the list under the factors', () => {
    const { nodes, links } = sample()
    const pos = x2kLayout(nodes, links)
    expect(Math.min(...ys(pos, nodes, 'gene'))).toBeGreaterThan(Math.max(...ys(pos, nodes, 'tf')))
  })
  it('gives the same picture every time (seeded) and a position to every node', () => {
    const { nodes, links } = sample()
    const a = x2kLayout(nodes, links), b = x2kLayout(nodes, links)
    expect(a).toEqual(b)
    expect(Object.keys(a)).toHaveLength(nodes.length)
    for (const p of Object.values(a)) { expect(Number.isFinite(p.x)).toBe(true); expect(Number.isFinite(p.y)).toBe(true) }
  })
  it('sizes nodes as X2K does: floor(sqrt(20 × links))', () => {
    expect(x2kRadius(5)).toBe(10); expect(x2kRadius(80)).toBe(40); expect(x2kRadius(0)).toBe(3)
    const pos = x2kLayout([{ id: 'k', kind: 'kinase' }, { id: 'a', kind: 'other' }, { id: 'b', kind: 'other' }], [{ from: 'k', to: 'a' }, { from: 'k', to: 'b' }])
    expect(pos.k.r).toBe(Math.floor(Math.sqrt(40)))
  })
  it('uses the colours of the X2K page', () => {
    expect(X2K_COLORS).toMatchObject({ kinase: '#3E8CD6', tf: '#FF546D', other: '#d3d3d3' })
  })
})

describe('network legend in the exported image', async () => {
  const { networkExportSize, networkSvg } = await import('../components/charts')
  const el = { clientWidth: 600, clientHeight: 400 } as HTMLElement
  const legend = [{ kind: 'node' as const, label: 'Kinase', color: '#3E8CD6' }, { kind: 'link' as const, label: 'Phosphorylation', color: '#269C26' }]
  const o = { scale: 1, area: 'all', legend: true, plain: false, light: false } as RenderOptions
  const net = { body: { nodes: {}, nodeIndices: [], edges: {}, edgeIndices: [] }, getBoundingBox: () => ({}), DOMtoCanvas: (p: unknown) => p }
  it('adds a legend band under the title', () => {
    expect(networkExportSize(el, 'X2K network', legend)).toEqual({ w: 600, h: 468 })
    expect(networkExportSize(el, undefined, legend)).toEqual({ w: 600, h: 428 })
    expect(networkExportSize(el, 'X2K network', [])).toEqual({ w: 600, h: 440 })
  })
  it('draws a dot for each kind of node and a line for each kind of link', () => {
    vi.stubGlobal('document', { documentElement: {} })
    vi.stubGlobal('getComputedStyle', () => ({ getPropertyValue: () => '' }))
    const s = networkSvg(net as never, el, o, 600, 400, 'X2K network', undefined, legend)
    vi.unstubAllGlobals()
    expect(s).toMatch(/<svg [^>]*height="468"/)
    expect(s).toContain('<circle'); expect(s).toContain('fill="#3E8CD6"')
    expect(s).toMatch(/<line [^>]*stroke="#269C26"/)
    expect(s).toContain('>Phosphorylation</text>')
  })
  it('draws names lifted into the nodes at their centre', () => {
    vi.stubGlobal('document', { documentElement: {} })
    vi.stubGlobal('getComputedStyle', () => ({ getPropertyValue: () => '' }))
    const nd = (vadjust?: number) => ({ id: 'a', x: 50, y: 80, labelModule: { size: { left: 30, top: 104, width: 40, height: 14 } },
      options: { shape: 'dot', size: 10, label: 'TP53', color: { background: '#fff', border: '#000' }, font: { color: '#000', size: 14, vadjust } } })
    const one = (n: ReturnType<typeof nd>) => networkSvg({ ...net, body: { nodes: { a: n }, nodeIndices: ['a'], edges: {}, edgeIndices: [] },
      getBoundingBox: () => ({ left: 40, right: 60, top: 70, bottom: 90 }) } as never, el, o, 600, 400)
    const inside = one(nd(-26)), below = one(nd())
    vi.unstubAllGlobals()
    expect(inside).toMatch(/<text x="50" y="80" [^>]*>TP53</)
    expect(below).not.toMatch(/<text x="50" y="80" /)
  })
})
