import { forceCollide, forceManyBody, forceSimulation, forceX, forceY, type SimulationNodeDatum } from 'd3-force'

/**
 * The X2K network layout of the X2K web page (MaayanLab/x2k_web, src/main/webapp/js/network.js,
 * Apache-2.0; Clarke et al. 2018): kinases on top, transcription factors at the bottom, the
 * connecting proteins between them, spread by the page's d3 forces; plus rows under the factors for
 * the genes of the list, which the X2K page does not draw. A fixed random seed gives the same
 * picture for the same result.
 */
export type X2KKind = 'kinase' | 'other' | 'tf' | 'gene'

/** X2K's own colours (legend of the X2K page); the genes of the list keep Flame's orange. */
export const X2K_COLORS: Record<X2KKind, string> = { kinase: '#3E8CD6', other: '#d3d3d3', tf: '#FF546D', gene: '#f97316' }
/** Links from a kinase are phosphorylations (green), the others protein interactions (grey). */
export const X2K_LINK_COLORS = { phosphorylation: '#269C26', ppi: '#d3d3d3', target: '#fdba74' }

/** Node radius on the X2K page: grows with the number of links. */
export const x2kRadius = (degree: number) => Math.max(3, Math.floor(Math.sqrt(20 * degree)))

interface SimNode extends SimulationNodeDatum { id: string; kind: X2KKind; r: number }

/** A seeded random source (LCG), so the layout does not change between openings. */
function lcg(seed = 42) {
  let s = seed >>> 0
  return () => ((s = (Math.imul(1664525, s) + 1013904223) >>> 0) / 4294967296)
}

/**
 * Positions for the network's nodes (ids, kinds, links) in the X2K layout. Returns x/y per id and
 * the node radius X2K uses. `ticks` is how long the simulation runs (d3's default cooling is ~300).
 *
 * As on the X2K page, kinases form the top row and transcription factors the bottom row, with the
 * connecting proteins between them, spread sideways by the page's forces (charge -600, collision by
 * radius, pull to the centre 0.4). The page reaches those rows only by pushing nodes up and down on
 * every step, which fails in larger networks (a kinase that starts in the middle stays stuck behind
 * the connecting proteins), so here the two rows are fixed and the connecting proteins kept in the
 * band between them. The genes of the list (not drawn by the X2K page) go in rows under the factors,
 * left to right in the order of the factors that target them.
 */
export function x2kLayout(nodes: { id: string; kind: X2KKind }[], links: { from: string; to: string }[], ticks = 300) {
  const degree = new Map<string, number>()
  for (const l of links) { degree.set(l.from, (degree.get(l.from) ?? 0) + 1); degree.set(l.to, (degree.get(l.to) ?? 0) + 1) }
  const all: SimNode[] = nodes.map((n) => ({ id: n.id, kind: n.kind, r: x2kRadius(degree.get(n.id) ?? 0) }))
  const sim = all.filter((n) => n.kind !== 'gene')
  const geneNodes = all.filter((n) => n.kind === 'gene')
  // The page's "magic number": the drawing grows with the square root of the number of nodes.
  const coeff = Math.max(0.7, Math.round(Math.sqrt(sim.length / 70) * 10) / 10)
  const width = 1000 * coeff, height = 600 * coeff
  const maxR = (k: X2KKind) => Math.max(10, ...sim.filter((n) => n.kind === k).map((n) => n.r))
  const kinY = maxR('kinase') + 10, tfY = height - maxR('tf') - 10
  const bandTop = kinY + maxR('kinase') + 30 * coeff, bandBottom = tfY - maxR('tf') - 30 * coeff

  const rnd = lcg(7)
  const rows = { kinase: sim.filter((n) => n.kind === 'kinase'), tf: sim.filter((n) => n.kind === 'tf') }
  for (const [kind, row] of Object.entries(rows)) {
    // Start the row spread over the middle of the width, in a shuffled order; the forces pack it.
    const order = row.map((_, i) => i).sort(() => rnd() - 0.5)
    row.forEach((n, i) => { n.x = width * (0.2 + (0.6 * (order[i] + 0.5)) / row.length); n.fy = kind === 'kinase' ? kinY : tfY })
  }
  for (const n of sim) if (n.kind === 'other') { n.x = width * (0.1 + 0.8 * rnd()); n.y = bandTop + (bandBottom - bandTop) * rnd() }

  // All nodes stay inside the frame sideways; the connecting proteins stay in their band.
  const boxForce = () => {
    for (const n of sim) {
      n.x = Math.max(n.r, Math.min(width - n.r, n.x!))
      if (n.kind === 'other') n.y = Math.max(bandTop + n.r, Math.min(bandBottom - n.r, n.y!))
    }
  }
  const s = forceSimulation(sim)
    .randomSource(lcg())
    .force('box_force', boxForce)
    .force('charge_force', forceManyBody<SimNode>().strength(-600))
    .force('forceCollide', forceCollide<SimNode>((d) => d.r + 2).strength(1).iterations(3))
    .force('forceX', forceX<SimNode>(width / 2).strength(0.4))
    .force('forceY', forceY<SimNode>((bandTop + bandBottom) / 2).strength((d) => (d.kind === 'other' ? 0.5 : 0)))
    .stop()
  s.tick(ticks)
  boxForce()
  const pos: Record<string, { x: number; y: number; r: number }> = {}
  for (const n of sim) pos[n.id] = { x: n.x!, y: n.fy ?? n.y!, r: n.r }

  // Genes: under the mean position of their factors, in as many rows as needed (about 60 units apart).
  if (geneNodes.length) {
    const tfX = new Map(sim.filter((n) => n.kind === 'tf').map((n) => [n.id, pos[n.id].x]))
    const anchor = new Map<string, number[]>()
    for (const l of links) {
      const [t, g] = tfX.has(l.from) ? [l.from, l.to] : tfX.has(l.to) ? [l.to, l.from] : [null, null]
      if (t && g) anchor.set(g, [...(anchor.get(g) ?? []), tfX.get(t)!])
    }
    const at = (id: string) => { const xs = anchor.get(id); return xs?.length ? xs.reduce((a, b) => a + b, 0) / xs.length : width / 2 }
    const sorted = [...geneNodes].sort((a, b) => at(a.id) - at(b.id) || a.id.localeCompare(b.id))
    const perRow = Math.max(1, Math.floor(width / 60))
    const nRows = Math.ceil(sorted.length / perRow)
    const nCols = Math.ceil(sorted.length / nRows)
    const gap = nCols > 1 ? Math.min(90, (width - 40) / (nCols - 1)) : 0
    const x0 = (width - gap * (nCols - 1)) / 2, top = tfY + maxR('tf') + 70 * coeff
    // Column by column, so the order runs left to right; every other column is shifted half a row down.
    sorted.forEach((n, i) => {
      const col = Math.floor(i / nRows), row = i % nRows
      pos[n.id] = { x: x0 + col * gap, y: top + (row + (col % 2) * 0.5) * 40, r: n.r }
    })
  }
  return pos
}
