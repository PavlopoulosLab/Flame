import { describe, expect, it } from 'vitest'
import { QR_MARGIN, qrMatrix, qrSvg } from './qr'

describe('workspace link QR code', () => {
  const url = 'https://flame.example.org/w/0123456789abcdef0123456789abcdef'
  it('is a square code with the three finder patterns', () => {
    const m = qrMatrix(url)
    const n = m.length
    expect(n).toBeGreaterThanOrEqual(21)
    expect((n - 17) % 4).toBe(0)                                  // version v has 4v + 17 modules
    m.forEach((row) => expect(row).toHaveLength(n))
    // Finder pattern: a 7x7 dark ring with a 3x3 dark centre, at three corners.
    const finder = (r0: number, c0: number) => [0, 6].every((k) => [0, 1, 2, 3, 4, 5, 6].every((j) => m[r0 + k][c0 + j] && m[r0 + j][c0 + k]))
      && !m[r0 + 1][c0 + 1] && m[r0 + 3][c0 + 3]
    expect(finder(0, 0) && finder(0, n - 7) && finder(n - 7, 0)).toBe(true)
  })
  it('differs between links and is the same for the same link', () => {
    expect(qrMatrix(url)).toEqual(qrMatrix(url))
    expect(qrMatrix(url)).not.toEqual(qrMatrix(url.replace('0123', '9999')))
  })
  it('draws an SVG with a white quiet zone of 4 modules', () => {
    const svg = qrSvg(url, 200)
    const n = qrMatrix(url).length + 2 * QR_MARGIN
    expect(svg).toContain(`viewBox="0 0 ${n} ${n}"`)
    expect(svg).toContain('width="200"')
    expect(svg).toContain(`<rect width="${n}" height="${n}" fill="#fff"/>`)
    expect(svg).toMatch(/^<svg[^>]*><rect[^>]*\/><path d="M4 4h1v1h-1z/)   // the first dark module sits inside the margin
    expect(svg).not.toContain('<script')
  })
})

describe('local links', async () => {
  const { isLocalUrl } = await import('../components/QrCode')
  it('are told apart from links other devices can open', () => {
    expect(isLocalUrl('http://127.0.0.1:8001/w/abc')).toBe(true)
    expect(isLocalUrl('http://localhost:8000/w/abc')).toBe(true)
    expect(isLocalUrl('http://[::1]:8000/w/abc')).toBe(true)
    expect(isLocalUrl('https://flame.example.org/w/abc')).toBe(false)
    expect(isLocalUrl('http://192.168.1.20:8000/w/abc')).toBe(false)
    expect(isLocalUrl('not a url')).toBe(false)
  })
})
