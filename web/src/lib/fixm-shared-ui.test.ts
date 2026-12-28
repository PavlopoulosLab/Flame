import { strFromU8, unzipSync } from 'fflate'
import { afterEach, describe, expect, it, vi } from 'vitest'
import { autoBreak } from './axisBreak'
import { htmlElementToString, htmlFigureSize, renderImage, type ImageSource } from './imageExport'
import { reverseScale, sequentialScale } from './palette'
import { buildXlsx } from './xlsx'

afterEach(() => vi.unstubAllGlobals())

// M88: an empty sheet must not have an empty <cols> element (Excel asks to repair the file).
describe('xlsx sheet with no columns', () => {
  it('writes no <cols> element', () => {
    const s = strFromU8(unzipSync(buildXlsx([{ name: 'Traits', rows: [] }]))['xl/worksheets/sheet1.xml'])
    expect(s).not.toContain('<cols>')
    expect(s).not.toContain('</cols>')
  })
  it('still writes column widths when the columns are given', () => {
    const s = strFromU8(unzipSync(buildXlsx([{ name: 'Traits', rows: [], columns: ['Variant', 'Trait'] }]))['xl/worksheets/sheet1.xml'])
    expect(s).toMatch(/<cols><col min="1" max="1" width="\d+" customWidth="1"\/><col min="2"/)
  })
})

// M99: a bar of height 0 must not pull the break down to 0.
describe('autoBreak with a zero bar', () => {
  const bars = [{ top: 10, bottom: 8 }, { top: 9, bottom: 7 }, { top: 1, bottom: 0.8 }]
  it('breaks between the tall bars and the short ones, as without the zero bar', () => {
    expect(autoBreak(bars)).toEqual([1.5, 5.9])
    expect(autoBreak([...bars, { top: 0, bottom: 0 }])).toEqual([1.5, 5.9])
  })
  it('does not break when the only other bars are 0', () => {
    expect(autoBreak([{ top: 10, bottom: 8 }, { top: 0, bottom: 0 }])).toBeNull()
  })
})

// M100: Plotly has no "Plasma" scale; the vivid palette gives its stops.
describe('vivid continuous scale', () => {
  it('is Plasma as explicit stops, low to high', () => {
    const s = sequentialScale('vivid', 'YlOrRd')
    expect(Array.isArray(s)).toBe(true)
    const stops = s as [number, string][]
    expect(stops[0]).toEqual([0, '#0d0887'])
    expect(stops[stops.length - 1]).toEqual([1, '#f0f921'])
    expect(reverseScale(s)).toBe(false)
  })
})

// M101: the canvas and PDF page take the size without the legend when the legend is left out.
describe('renderImage size', () => {
  it('asks the figure for its size with the legend option', async () => {
    vi.stubGlobal('document', { documentElement: { getAttribute: () => null } })
    const canvas = { width: 10, height: 10, toBlob: (cb: (b: Blob) => void) => cb(new Blob(['x'])) }
    const size = vi.fn(() => ({ w: 10, h: 10 }))
    const src: ImageSource = { name: 'f', size, features: { legend: true }, svg: () => '<svg/>', raster: () => canvas as unknown as HTMLCanvasElement }
    await renderImage(src, { format: 'png', backgroundMode: 'white', plain: false, filename: 'f', scale: 1, legend: false, area: 'all' })
    expect(size).toHaveBeenCalledWith('all', false)
  })
})

// M102: an HTML figure that scrolls sideways is exported at its full width.
describe('wide HTML figure export', () => {
  const fakeEl = () => ({
    getBoundingClientRect: () => ({ top: 0, bottom: 300, width: 1100 }),
    scrollWidth: 2200, clientWidth: 1100,
    children: [{ hasAttribute: () => false, getBoundingClientRect: () => ({ bottom: 300 }) }],
    querySelectorAll: () => [],
    cloneNode: () => {
      const attrs: Record<string, string> = {}
      return { style: {} as Record<string, string>, attrs, setAttribute: (k: string, v: string) => { attrs[k] = v }, querySelectorAll: () => [] }
    },
  })
  it('measures the scrolled content, not only the visible box', () => {
    expect(htmlFigureSize(fakeEl() as unknown as HTMLElement)).toEqual({ w: 2200, h: 300 })
  })
  it('keeps the visible width when nothing scrolls', () => {
    expect(htmlFigureSize({ ...fakeEl(), scrollWidth: 1100 } as unknown as HTMLElement).w).toBe(1100)
  })
  it('draws the full width, from the scrolled start, without HTML in the SVG', () => {
    vi.stubGlobal('document', { documentElement: { getAttribute: () => null } })
    vi.stubGlobal('getComputedStyle', () => ({ display: 'block', visibility: 'visible', opacity: '1', backgroundColor: 'rgba(10, 20, 30, 0.5)', borderTopWidth: '0px', borderTopLeftRadius: '3px' }))
    const bar = { nodeType: 1, hasAttribute: () => false, childNodes: [], getBoundingClientRect: () => ({ left: 100, top: 40, width: 20, height: 50 }) }
    const el = { ...fakeEl(), hasAttribute: () => false, childNodes: [bar], scrollLeft: 300, getBoundingClientRect: () => ({ left: 50, top: 0, bottom: 300, width: 1100, height: 300 }) }
    const svg = htmlElementToString(el as unknown as HTMLElement, { scale: 1, background: null, light: false, legend: true, area: 'all', plain: false })
    expect(svg).toContain('width="2200"')
    expect(svg).not.toContain('foreignObject')
    expect(svg).toContain('<rect x="350" y="40" width="20" height="50" rx="3" fill="rgb(10,20,30)" fill-opacity="0.5"/>')
  })
})
