import { createElement } from 'react'
import { renderToStaticMarkup } from 'react-dom/server'
import { describe, expect, it, vi } from 'vitest'

// Render without a browser: the UpSet's picked bars (its only array state) start as `st.picked`.
const st = vi.hoisted(() => ({ picked: [] as string[], plain: false }))
vi.mock('react', async (orig) => {
  const R = await orig<typeof import('react')>()
  const useState = <T,>(init: T | (() => T)) => {
    const v = typeof init === 'function' ? (init as () => T)() : init
    return [Array.isArray(v) ? (st.picked as unknown as T) : v, () => {}]
  }
  return { ...R, default: { ...R, useState }, useState }
})
// "Plain" mode is what the export dialog switches on to leave out selection highlighting.
vi.mock('../lib/imageExport', async (orig) => ({ ...(await orig<typeof import('../lib/imageExport')>()), usePlainSelection: <T,>(s: T, empty: T) => (st.plain ? empty : s) }))

const { ChordDiagram, SetOverlapUpSet } = await import('./viz')

// L113: with "Leave out selection highlighting", the picked UpSet bars are drawn as not picked.
describe('UpSet export without selection highlighting', () => {
  const html = (plain: boolean) => {
    st.picked = ['10']; st.plain = plain
    return renderToStaticMarkup(createElement(SetOverlapUpSet, {
      sets: [{ id: 'a', label: 'A' }, { id: 'b', label: 'B' }], colors: ['#f00', '#00f'],
      membership: [{ item: 'x', sets: ['a'] }, { item: 'y', sets: ['a', 'b'] }],
    }))
  }
  it('draws the picked bar as active on screen', () => {
    expect(html(false)).toMatch(/class="upset-col active"/)
  })
  it('leaves the highlighting out while an image is saved', () => {
    const out = html(true)
    expect(out).not.toMatch(/upset-col active/)
    expect(out).not.toMatch(/aria-pressed="true"/)
  })
})

// L115: the arc number is a sum over ribbons, so the tooltip must not call it a total of shared items.
describe('chord arc tooltip', () => {
  it('says the number is summed over the ribbons', () => {
    // Term A shares the same 2 genes with B and with C: 4 summed over its ribbons, 2 distinct genes.
    const out = renderToStaticMarkup(createElement(ChordDiagram, { names: ['A', 'B', 'C'], colors: ['#f00', '#0f0', '#00f'], matrix: [[0, 2, 2], [2, 0, 2], [2, 2, 0]] }))
    const titles = [...out.matchAll(/<title>(.*?)<\/title>/g)].map((m) => m[1])
    const arcA = titles.find((t) => t.startsWith('A:'))!
    expect(arcA).toContain('A: 4 shared genes')
    expect(arcA).not.toMatch(/in total/)
    expect(arcA).toMatch(/summed over its ribbons/)
  })
})
