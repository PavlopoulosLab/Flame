import { beforeEach, describe, expect, it, vi } from 'vitest'
import { FORMATS, renderImage, splitAlpha, type ImageSource } from './imageExport'

const store = () => {
  const m = new Map<string, string>()
  return { getItem: (k: string) => m.get(k) ?? null, setItem: (k: string, v: string) => { m.set(k, v) }, removeItem: (k: string) => { m.delete(k) }, key: (i: number) => [...m.keys()][i] ?? null, get length() { return m.size }, clear: () => m.clear() }
}

describe('figure settings in the session file', () => {
  beforeEach(() => { vi.resetModules(); vi.stubGlobal('localStorage', store()); vi.stubGlobal('sessionStorage', store()) })

  it('saves and restores the palette of each view and the colours of each chart', async () => {
    localStorage.setItem('flame-palette:results:chord', 'cb')
    localStorage.setItem('flame-palette:results:hive', 'nonsense')
    localStorage.setItem('flame-chart-colours:flame_volcano', '{"Up":"#112233"}')
    localStorage.setItem('unrelated', 'x')
    const prefs = (await import('../features/session/Session')).collectPrefs()
    expect(prefs).toEqual({ 'flame-palette:results:chord': 'cb', 'flame-chart-colours:flame_volcano': '{"Up":"#112233"}' })

    // Another browser.
    vi.resetModules(); vi.stubGlobal('localStorage', store()); vi.stubGlobal('sessionStorage', store())
    vi.stubGlobal('document', { documentElement: { setAttribute: () => {}, removeAttribute: () => {} } })
    const { applyPrefs } = await import('../features/session/Session')
    const { getChartColours } = await import('./chartColors')
    expect(getChartColours('flame_volcano')).toEqual({}) // read before the file is loaded, as an open page does
    applyPrefs(prefs)
    expect(localStorage.getItem('flame-palette:results:chord')).toBe('cb')
    expect(getChartColours('flame_volcano')).toEqual({ Up: '#112233' })
  })

  it('ignores broken values in a session file', async () => {
    vi.stubGlobal('document', { documentElement: { setAttribute: () => {}, removeAttribute: () => {} } })
    const { applyPrefs } = await import('../features/session/Session')
    applyPrefs({ 'flame-palette:results:chord': 'javascript:1', 'flame-chart-colours:x': '{"a":"url(evil)"}', 'flame-chart-colours:y': 'not json', 'flame-chart-colours:z': 5 as unknown as string })
    expect(localStorage.length).toBe(0)
  })
})

describe('vector export', () => {
  it('offers PDF as a vector format', () => {
    expect(FORMATS.filter((f) => f.vector).map((f) => f.value)).toEqual(['svg', 'pdf'])
  })
  it('splits colours into a solid colour and an opacity', () => {
    expect(splitAlpha('rgb(1, 2, 3)')).toEqual({ color: 'rgb(1,2,3)', alpha: 1 })
    expect(splitAlpha('rgba(1, 2, 3, 0.5)')).toEqual({ color: 'rgb(1,2,3)', alpha: 0.5 })
    expect(splitAlpha('rgba(0, 0, 0, 0)')).toBeNull()
    expect(splitAlpha('transparent')).toBeNull()
  })
  it('falls back to an image, and says so, when the vector PDF fails', async () => {
    vi.doMock('./svgPdf', () => ({ svgToPdf: () => Promise.reject(new Error('the PDF font has no “漢”')) }))
    vi.spyOn(console, 'warn').mockImplementation(() => {})
    vi.stubGlobal('document', { documentElement: { getAttribute: () => null } })
    const notes: string[] = []
    const canvasAsked = vi.fn(() => { throw new Error('stop here') })
    const src: ImageSource = { name: 'x', size: () => ({ w: 10, h: 10 }), features: {}, svg: () => '<svg/>', raster: canvasAsked }
    await expect(renderImage(src, { format: 'pdf', scale: 1, backgroundMode: 'white', area: 'all', legend: true, plain: false, filename: 'x' }, (n) => notes.push(n))).rejects.toThrow('stop here')
    expect(canvasAsked).toHaveBeenCalledWith(expect.objectContaining({ scale: 3 }))
    expect(notes[0]).toContain('漢')
  })
})
