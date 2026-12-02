import { createElement } from 'react'
import { renderToStaticMarkup } from 'react-dom/server'
import { describe, expect, it } from 'vitest'
import { PromoVideo, PROMO_VIDEO_ID } from './Home'

describe('Home page promotional video', () => {
  it('shows only our own poster and a play button until the visitor presses play', () => {
    const html = renderToStaticMarkup(createElement(PromoVideo))
    expect(html).not.toContain('<iframe')                 // nothing from YouTube is loaded, so nothing plays
    expect(html).not.toMatch(/youtube/i)
    expect(html).toContain('/promo/flame3-video-poster.jpg')
    expect(html).toMatch(/<button[^>]*aria-label="Play the video/)
  })

  it('points at the Flame 3.0 video', () => {
    expect(PROMO_VIDEO_ID).toBe('fRxZ5bxrmhE')
  })
})
