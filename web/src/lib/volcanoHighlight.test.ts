import { describe, expect, it } from 'vitest'
import {
  addGenes, EMPTY_HIGHLIGHTS, haloShadow, highlightLabels, highlightTraces, labelName, MAX_LABELS, matchGenes, newGroup, parseGeneQuery,
  recolourGroups, removeGene, sanitizeHighlights, type Highlights,
} from './volcanoHighlight'
import { applyChartColours, colourRoles, OWN_COLOURS } from './chartColors'
import { textHaloToStroke } from './imageExport'

const pt = (id: string, logfc: number, pvalue: number, pointId = id) => ({ pointId, id, logfc, pvalue, negLog10p: -Math.log10(pvalue) })
const POINTS = [pt('TP53', 2, 1e-5), pt('MYC', -1.5, 1e-3), pt('HOXA1', 0.2, 0.5), pt('HOXB2', 3, 1e-8), pt('TP53', 1, 0.01, 'TP53#2')]
const IDS = [...new Set(POINTS.map((p) => p.id))]

function withGroups(...genes: string[][]): Highlights {
  let groups = [newGroup([])]
  genes.forEach((g, i) => { if (i) groups = [...groups, newGroup(groups)]; groups = addGenes(groups, groups[i].id, g) })
  return { ...EMPTY_HIGHLIGHTS, groups }
}

describe('typed genes', () => {
  it('splits on commas, spaces, semicolons and new lines, without repeats', () => {
    expect(parseGeneQuery(' TP53, MYC;\nEGFR  TP53 ')).toEqual(['TP53', 'MYC', 'EGFR'])
  })
  it('matches case-insensitively and returns the table spelling', () => {
    expect(matchGenes(['tp53', 'Myc', 'FOO'], IDS)).toEqual({ found: ['TP53', 'MYC'], missing: ['FOO'] })
  })
  it('expands * wildcards; a bare * matches nothing', () => {
    expect(matchGenes(['hox*'], IDS).found).toEqual(['HOXA1', 'HOXB2'])
    expect(matchGenes(['*'], IDS)).toEqual({ found: [], missing: ['*'] })
    expect(matchGenes(['HOX.*'], IDS).found).toEqual([]) // dots are literal
  })
})

describe('groups', () => {
  it('gives new groups distinct ids, names and colours', () => {
    const a = newGroup([]), b = newGroup([a])
    expect(a.id).not.toBe(b.id)
    expect([a.name, b.name]).toEqual(['Highlighted genes', 'Group 2']) // one set by default; groups only when asked
    expect(a.labels).toBe(true) // gene names printed by default
    expect(a.color).not.toBe(b.color)
  })
  it('a gene belongs to one group: adding it elsewhere moves it', () => {
    const h = withGroups(['TP53', 'MYC'], ['HOXA1'])
    const moved = addGenes(h.groups, h.groups[1].id, ['MYC', 'HOXA1'])
    expect(moved[0].genes).toEqual(['TP53'])
    expect(moved[1].genes).toEqual(['HOXA1', 'MYC'])
    expect(removeGene(moved, moved[1].id, 'HOXA1')[1].genes).toEqual(['MYC'])
  })
  it('recolours every group from a palette', () => {
    const h = withGroups(['TP53'], ['MYC'], ['HOXA1'])
    expect(recolourGroups(h.groups, ['#111111', '#222222']).map((g) => g.color)).toEqual(['#111111', '#222222', '#111111'])
  })
})

describe('drawing', () => {
  it('draws one trace per visible group with every row of its genes, in the group style', () => {
    const h = withGroups(['TP53'], ['MYC'])
    h.groups[0] = { ...h.groups[0], color: '#123456', symbol: 'diamond', size: 14, outline: '#ffffff', outlineWidth: 2, name: 'Tumour suppressors' }
    const tr = highlightTraces(POINTS, h, { gl: false })
    expect(tr).toHaveLength(2)
    expect(tr[0]).toMatchObject({ name: 'Tumour suppressors', type: 'scatter', meta: OWN_COLOURS, customdata: ['TP53', 'TP53#2'],
      marker: { color: '#123456', symbol: 'diamond', size: 14, line: { color: '#ffffff', width: 2 } } })
    expect(highlightTraces(POINTS, h, { gl: true })[0].type).toBe('scattergl')
    h.groups[1] = { ...h.groups[1], visible: false }
    expect(highlightTraces(POINTS, h, { gl: false })).toHaveLength(1)
  })
  it('rings selected highlighted points', () => {
    const tr = highlightTraces(POINTS, withGroups(['TP53']), { gl: false, selected: new Set(['TP53#2']) })
    expect(tr[0].marker.line).toEqual({ width: [1, 2], color: ['#000000', '#f97316'] })
  })
  it('labels each gene once, at its most significant row, and keeps moved labels where they were put', () => {
    const h = withGroups(['TP53', 'MYC'])
    const name = labelName(h.groups[0].id, 'TP53')
    h.offsets[name] = { ax: 40, ay: -60 }
    const { annotations } = highlightLabels(POINTS, h)
    expect(annotations.map((a) => a.text)).toEqual(['TP53', 'MYC'])
    expect(annotations[0]).toMatchObject({ name, x: 2, y: 5, ax: 40, ay: -60 })
    expect((annotations[1].ax as number) < 0).toBe(true) // down-regulated: label to the left
  })
  it('hides label lines without losing the offset, escapes names and caps the number of labels', () => {
    const h = withGroups(['<b>'])
    h.options = { ...h.options, arrows: false }
    const { annotations } = highlightLabels([pt('<b>', 1, 0.01)], h)
    expect(annotations[0]).toMatchObject({ text: '&lt;b&gt;', showarrow: true, arrowcolor: 'rgba(0,0,0,0)' })
    const many = Array.from({ length: MAX_LABELS + 5 }, (_, i) => pt(`G${i}`, 1, 0.01))
    const big = withGroups(many.map((p) => p.id))
    expect(highlightLabels(many, big)).toMatchObject({ dropped: 5 })
    big.groups[0] = { ...big.groups[0], labels: false }
    expect(highlightLabels(many, big).annotations).toHaveLength(0)
  })
})

describe('chart colours leave highlights alone', () => {
  it('no Colours role, and a chosen series colour of the same name does not repaint them', () => {
    const base = { type: 'scatter', mode: 'markers', name: 'Up-regulated', marker: { color: '#dc2626' } }
    const hl = { type: 'scatter', mode: 'markers', name: 'Up-regulated', meta: OWN_COLOURS, marker: { color: '#123456' } }
    expect(colourRoles([base, hl], []).map((r) => r.key)).toEqual(['t:Up-regulated'])
    const out = applyChartColours([base, hl], {}, { 't:Up-regulated': '#00ff00' }, [])
    expect((out.data[0].marker as { color: string }).color).toBe('#00ff00')
    expect((out.data[1].marker as { color: string }).color).toBe('#123456')
  })
})

describe('stored highlights', () => {
  it('round-trips and repairs bad values', () => {
    const h = withGroups(['TP53'])
    h.offsets.x = { ax: 1, ay: 2 }
    expect(sanitizeHighlights(JSON.parse(JSON.stringify(h)))).toEqual(h)
    const bad = sanitizeHighlights({ groups: [{ id: 'a', color: 'red', size: 900, symbol: 'blob', genes: ['A', 'A', 3] }, 'x'], options: { othersOpacity: -1 }, offsets: { y: { ax: 'no' } } })
    expect(bad.groups).toHaveLength(1)
    expect(bad.groups[0]).toMatchObject({ id: 'a', size: 30, symbol: 'circle', genes: ['A'] })
    expect(bad.groups[0].color).toMatch(/^#[0-9a-f]{6}$/)
    expect(bad.options.othersOpacity).toBe(0.05)
    expect(bad.offsets).toEqual({})
    expect(sanitizeHighlights(null)).toEqual(EMPTY_HIGHLIGHTS)
  })
})

describe('label halos', () => {
  it('are on by default (white, 2 px): a ring of text-shadows in the halo colour; can be turned off', () => {
    const h = withGroups(['TP53'])
    expect((highlightLabels(POINTS, h).annotations[0].font as { shadow: string }).shadow).toBe(haloShadow('#ffffff', 2))
    h.groups[0] = { ...h.groups[0], halo: false }
    expect(highlightLabels(POINTS, h).annotations[0].font).not.toHaveProperty('shadow')
    h.groups[0] = { ...h.groups[0], halo: true, haloColor: '#ffff00', haloWidth: 3 }
    const shadow = (highlightLabels(POINTS, h).annotations[0].font as { shadow: string }).shadow
    expect(shadow).toBe(haloShadow('#ffff00', 3))
    expect(shadow.split(', ')).toHaveLength(16)
  })
  it('become an SVG outline in the exported image, as the browser writes them', () => {
    // How the browser serialises haloShadow('#ffffff', 2) in Plotly's SVG.
    const ring = haloShadow('#ffffff', 2).split(', ').map((e) => `rgb(255, 255, 255) ${e.replace(' #ffffff', '')}`).join(', ')
    const svg = `<text class="annotation-text" style="font-size: 11px; fill: rgb(47, 54, 61); text-shadow: ${ring}; white-space: pre;">TP53</text>`
    const out = textHaloToStroke(svg)
    expect(out).toContain('stroke: rgb(255,255,255); stroke-width: 4px; stroke-linejoin: round; paint-order: stroke fill;')
    expect(out).not.toContain('text-shadow')
    expect(out).toContain('white-space: pre;')
  })
  it('leave other text shadows alone', () => {
    const soft = '<text style="text-shadow: rgb(0, 0, 0) 1px 1px 2px;">x</text>'
    expect(textHaloToStroke(soft)).toBe(soft)
  })
})
