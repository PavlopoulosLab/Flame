import { describe, expect, it, vi } from 'vitest'
vi.mock('plotly.js-dist-min', () => ({ default: {} }))
vi.stubGlobal('localStorage', { getItem: () => null, setItem: () => {}, removeItem: () => {} })
vi.stubGlobal('sessionStorage', { getItem: () => null, setItem: () => {}, removeItem: () => {} })
const { applyChartText, applyDataText, sanitizeChartText } = await import('./chartText')
const { separateBoxes, visOptions, DEFAULT_STYLE } = await import('./networkStyle')
const big = sanitizeChartText({ xTick: { size: 16 }, yTick: { size: 16 }, xTitle: { size: 16 }, legend: { size: 16, bold: true }, labels: { size: 14 } })

describe('text style of a whole figure', () => {
  it('changes nothing until a style is chosen', () => {
    const d = [{ type: 'heatmap', colorbar: { title: { text: 'z' } } }]
    expect(applyDataText(d, sanitizeChartText(null))).toBe(d)
  })
  it('reaches colour bars, names in the plot and bar labels, not the data', () => {
    const [h, s, b, hidden] = applyDataText([{ type: 'heatmap', z: [[1]], colorbar: { title: { text: 'Terms' } } }, { mode: 'text+markers', x: [1] }, { type: 'bar', textposition: 'outside' }, { type: 'bar', textposition: 'none' }], big) as Record<string, any>[]
    expect(h.colorbar.tickfont).toMatchObject({ size: 16, weight: 'bold' })
    expect(h.colorbar.title.text).toContain('Terms')
    expect(h.z).toEqual([[1]])
    expect(s.textfont.size).toBe(14); expect(b.textfont.size).toBe(14); expect(hidden.textfont).toBeUndefined()
  })
  it('puts a legend row under a larger axis title and leaves labels with an arrow alone', () => {
    const l = applyChartText({ legend: { orientation: 'h', y: -0.2 }, xaxis: { title: { text: 'x' } }, margin: { b: 50 },
      annotations: [{ text: 'n = 8', showarrow: false }, { text: 'FKBP5', showarrow: true, font: { size: 11 } }] } as Record<string, unknown>, big) as Record<string, any>
    expect(l.legend).toMatchObject({ yref: 'container', yanchor: 'bottom' }); expect(l.margin.b).toBeGreaterThan(80)
    expect(l.annotations[0].font.size).toBe(14); expect(l.annotations[1].font.size).toBe(11)
  })
})

describe('names of a network kept apart', () => {
  it('takes overlapping boxes apart and moves nothing else', () => {
    const b = [{ x: 0, y: 0, w: 40, h: 20 }, { x: 10, y: 5, w: 40, h: 20 }, { x: 300, y: 0, w: 40, h: 20 }]
    const d = separateBoxes(b), p = b.map((q, i) => ({ ...q, x: q.x + d[i][0], y: q.y + d[i][1] }))
    expect(Math.abs(p[0].x - p[1].x) >= 39 || Math.abs(p[0].y - p[1].y) >= 19).toBe(true)
    expect(d[2]).toEqual([0, 0])
  })
  it('starts every layout from the same seed', () => { expect((visOptions({ ...DEFAULT_STYLE, engine: 'barnesHut' }, '#000', '#fff').layout as { randomSeed?: number }).randomSeed).toBe(7) })
})

describe('keys and notes of the figures', () => {
  it('wraps the legend of a network', async () => {
    const { legendSlots } = await import('../components/charts')
    const items = ['Transcription factor', 'Connecting protein', 'Kinase'].map((label) => ({ label, color: '#000', kind: 'node' as const }))
    expect(legendSlots(items, 2000).rows).toBe(1); expect(legendSlots(items, 260).rows).toBeGreaterThan(1)
  })
  it('sizes the bubble key like the bubbles', async () => {
    const { bubbleSizeKey } = await import('../pages/Compare')
    const k = bubbleSizeKey([4, 5, 6, 4]); expect(k.shapes.map((s) => s.x1 - s.x0)).toEqual([42, 50, 58])
    expect(k.annotations.map((a) => a.text)).toEqual(['Runs that<br>found it', '4', '5', '6'])
  })
  it('keeps the connecting proteins with the most links, and every kinase and factor', async () => {
    const { topConnecting, inGroup } = await import('../features/analyses/Analyses')
    const n = [{ id: 'K', type: 'kinase' }, { id: 'T', type: 'tf' }, { id: 'A', type: 'other' }, { id: 'B', type: 'other' }]
    expect(topConnecting(n, [{ from: 'K', to: 'B' }, { from: 'B', to: 'T' }, { from: 'A', to: 'K' }], 1).map((x) => x.id)).toEqual(['K', 'T', 'B'])
    expect(topConnecting(n, [], 0)).toHaveLength(4)
    expect(inGroup('Prednisone', 'dexamethasone, PREDNISONE')).toBe(true); expect(inGroup('Methylprednisolone', 'Prednisolone')).toBe(false)
  })
  it('places the names of close runs on different sides, and wraps a note', async () => {
    const { namePositions } = await import('../features/compare/Statistics')
    const at = namePositions([{ x: 0, y: 0, text: 'GeneCodis' }, { x: 1, y: 1, text: 'g:Profiler' }, { x: 1, y: 0.95, text: 'clusterProfiler' }])
    expect(at[1]).not.toBe(at[2])
    const { wrapNote } = await import('../features/inputs/benchPlot')
    expect(wrapNote('p < 0.05 by a test', 8)).toBe('p &lt; 0.05<br>by a<br>test')
  })
})
