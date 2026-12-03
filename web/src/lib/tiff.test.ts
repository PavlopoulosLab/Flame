import { describe, expect, it } from 'vitest'
import { encodeTiff, lzwEncode } from './tiff'

// Decoder written from the TIFF 6.0 specification (section 13), to check the encoder against.
function lzwDecode(src: Uint8Array): Uint8Array {
  const out: number[] = []
  let pos = 0, bits = 9
  const read = () => {
    let v = 0
    for (let i = 0; i < bits; i++, pos++) v = (v << 1) | ((src[pos >> 3] >> (7 - (pos & 7))) & 1)
    return v
  }
  let table: number[][] = []
  const init = () => { table = Array.from({ length: 258 }, (_, i) => [i]); bits = 9 }
  let old: number[] | null = null
  init()
  for (;;) {
    const code = read()
    if (code === 257) break
    if (code === 256) { init(); old = null; continue }
    let entry: number[]
    if (code < table.length) entry = table[code]
    else if (old) entry = [...old, old[0]]
    else throw new Error(`bad code ${code}`)
    out.push(...entry)
    if (old) table.push([...old, entry[0]])
    old = entry
    // "early change": widen one code before the table fills the current width
    if (table.length + 1 >= 1 << bits && bits < 12) bits++
  }
  return Uint8Array.from(out)
}

function readTiff(buf: Uint8Array) {
  const dv = new DataView(buf.buffer, buf.byteOffset, buf.byteLength)
  expect([buf[0], buf[1], dv.getUint16(2, true)]).toEqual([0x49, 0x49, 42])
  const ifd = dv.getUint32(4, true)
  const n = dv.getUint16(ifd, true)
  const tags = new Map<number, number[]>()
  for (let i = 0; i < n; i++) {
    const at = ifd + 2 + i * 12
    const tag = dv.getUint16(at, true), type = dv.getUint16(at + 2, true), count = dv.getUint32(at + 4, true)
    const size = { 2: 1, 3: 2, 4: 4, 5: 8 }[type]!
    const base = size * count > 4 ? dv.getUint32(at + 8, true) : at + 8
    const vals: number[] = []
    for (let k = 0; k < count; k++) {
      if (type === 3) vals.push(dv.getUint16(base + k * 2, true))
      else if (type === 4) vals.push(dv.getUint32(base + k * 4, true))
      else if (type === 5) vals.push(dv.getUint32(base + k * 8, true) / dv.getUint32(base + k * 8 + 4, true))
      else vals.push(buf[base + k])
    }
    tags.set(tag, vals)
  }
  expect([...tags.keys()]).toEqual([...tags.keys()].sort((a, b) => a - b)) // tags in ascending order
  const offs = tags.get(273)!, counts = tags.get(279)!
  const pixels = offs.flatMap((o, i) => [...lzwDecode(buf.subarray(o, o + counts[i]))])
  return { tags, pixels: Uint8Array.from(pixels) }
}

function noise(n: number, seed = 7) {
  const a = new Uint8Array(n)
  for (let i = 0; i < n; i++) { seed = (seed * 1103515245 + 12345) >>> 0; a[i] = seed >>> 24 }
  return a
}

describe('TIFF LZW', () => {
  it('round-trips flat, repetitive and random data, through table resets', () => {
    for (const data of [new Uint8Array(0), Uint8Array.of(9), new Uint8Array(100000).fill(255), noise(60000),
      Uint8Array.from({ length: 50000 }, (_, i) => (i * 7) % 251)]) {
      expect(lzwDecode(lzwEncode(data))).toEqual(data)
    }
  })
  it('compresses a flat figure background', () => {
    expect(lzwEncode(new Uint8Array(300000).fill(255)).length).toBeLessThan(3000)
  })
})

describe('TIFF export', () => {
  const w = 37, h = 2000 // several strips
  const rgba = noise(w * h * 4, 3)

  it('writes RGB with LZW, dpi and the pixels (alpha dropped) for a solid background', () => {
    const { tags, pixels } = readTiff(encodeTiff({ width: w, height: h, rgba, alpha: false, dpi: 288 }))
    expect(tags.get(256)).toEqual([w]); expect(tags.get(257)).toEqual([h])
    expect(tags.get(258)).toEqual([8, 8, 8]); expect(tags.get(277)).toEqual([3])
    expect(tags.get(259)).toEqual([5]); expect(tags.get(262)).toEqual([2])
    expect(tags.get(282)).toEqual([288]); expect(tags.get(283)).toEqual([288]); expect(tags.get(296)).toEqual([2])
    expect(tags.has(338)).toBe(false)
    expect(tags.get(273)!.length).toBeGreaterThan(1)
    expect(pixels).toEqual(rgba.filter((_, i) => i % 4 !== 3))
  })

  it('keeps unassociated alpha for a transparent background', () => {
    const { tags, pixels } = readTiff(encodeTiff({ width: w, height: h, rgba, alpha: true, dpi: 96 }))
    expect(tags.get(258)).toEqual([8, 8, 8, 8]); expect(tags.get(277)).toEqual([4]); expect(tags.get(338)).toEqual([2])
    expect(tags.get(282)).toEqual([96])
    expect(pixels).toEqual(rgba)
  })

  it('rejects pixel data of the wrong size', () => {
    expect(() => encodeTiff({ width: 2, height: 2, rgba: new Uint8Array(12), alpha: false, dpi: 96 })).toThrow()
  })
})
