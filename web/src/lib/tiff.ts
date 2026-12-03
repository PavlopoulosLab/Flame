/**
 * Baseline TIFF writer for figure export: 8-bit RGB or RGBA, LZW-compressed strips and the
 * resolution (dpi) recorded, the form journals ask for. Browsers cannot encode TIFF from a
 * canvas, so the file is built here from the canvas pixels.
 */

const CLEAR = 256, EOI = 257, FIRST = 258, MAX_FREE = 4094

/** TIFF LZW (MSB-first codes, 9-12 bits, "early change" as in libtiff). */
export function lzwEncode(data: Uint8Array): Uint8Array {
  let out = new Uint8Array(Math.max(64, data.length >> 1))
  let len = 0, acc = 0, accBits = 0
  const put = (code: number, bits: number) => {
    acc = (acc << bits) | code
    accBits += bits
    while (accBits >= 8) {
      if (len === out.length) { const n = new Uint8Array(out.length * 2); n.set(out); out = n }
      accBits -= 8
      out[len++] = (acc >>> accBits) & 0xff
    }
    acc &= (1 << accBits) - 1
  }
  // Dictionary: (prefix code << 8 | byte) -> code; a generation number marks the live entries, so a reset costs nothing.
  const codes = new Uint16Array(1 << 20)
  const gens = new Uint32Array(1 << 20)
  let gen = 1, next = FIRST, bits = 9, maxCode = 511
  const reset = () => { gen++; next = FIRST; bits = 9; maxCode = 511 }
  const added = () => {
    next++
    if (next === MAX_FREE) { put(CLEAR, bits); reset() }
    else if (next > maxCode) { bits++; maxCode = (1 << bits) - 1 }
  }
  put(CLEAR, bits)
  if (data.length) {
    let w = data[0]
    for (let i = 1; i < data.length; i++) {
      const k = data[i]
      const key = (w << 8) | k
      if (gens[key] === gen) { w = codes[key]; continue }
      put(w, bits)
      codes[key] = next; gens[key] = gen
      added()
      w = k
    }
    put(w, bits)
    added()
  }
  put(EOI, bits)
  if (accBits) put(0, 8 - accBits)
  return out.slice(0, len)
}

export interface TiffImage {
  width: number
  height: number
  /** Canvas pixels: RGBA, 4 bytes per pixel, not premultiplied (as getImageData returns them). */
  rgba: Uint8Array | Uint8ClampedArray
  /** Keep the alpha channel (transparent background); otherwise write RGB. */
  alpha: boolean
  dpi: number
}

/** Encode an image as a little-endian baseline TIFF. */
export function encodeTiff({ width, height, rgba, alpha, dpi }: TiffImage): Uint8Array {
  if (rgba.length !== width * height * 4) throw new Error('Pixel data does not match the image size.')
  const spp = alpha ? 4 : 3
  const rowBytes = width * spp
  // Strips of about 64 kB of pixels, each its own LZW stream.
  const rowsPerStrip = Math.max(1, Math.min(height, Math.floor(65536 / rowBytes)))
  const strips: Uint8Array[] = []
  for (let y0 = 0; y0 < height; y0 += rowsPerStrip) {
    const rows = Math.min(rowsPerStrip, height - y0)
    const raw = new Uint8Array(rows * rowBytes)
    if (alpha) raw.set(rgba.subarray(y0 * width * 4, (y0 + rows) * width * 4))
    else for (let p = 0, s = y0 * width * 4, n = rows * width; p < n; p++, s += 4) {
      raw[p * 3] = rgba[s]; raw[p * 3 + 1] = rgba[s + 1]; raw[p * 3 + 2] = rgba[s + 2]
    }
    strips.push(lzwEncode(raw))
  }
  const software = 'Flame 3.0\0'
  const res = Math.round(dpi * 100)
  type Entry = { tag: number; type: 3 | 4 | 5 | 2; count: number; values: number[] | string }
  const entries: Entry[] = [
    { tag: 256, type: 4, count: 1, values: [width] },
    { tag: 257, type: 4, count: 1, values: [height] },
    { tag: 258, type: 3, count: spp, values: Array(spp).fill(8) },
    { tag: 259, type: 3, count: 1, values: [5] },             // LZW
    { tag: 262, type: 3, count: 1, values: [2] },             // RGB
    { tag: 273, type: 4, count: strips.length, values: [] },  // strip offsets, filled in below
    { tag: 277, type: 3, count: 1, values: [spp] },
    { tag: 278, type: 4, count: 1, values: [rowsPerStrip] },
    { tag: 279, type: 4, count: strips.length, values: strips.map((s) => s.length) },
    { tag: 282, type: 5, count: 1, values: [res, 100] },
    { tag: 283, type: 5, count: 1, values: [res, 100] },
    { tag: 284, type: 3, count: 1, values: [1] },             // chunky
    { tag: 296, type: 3, count: 1, values: [2] },             // inch
    { tag: 305, type: 2, count: software.length, values: software },
    ...(alpha ? [{ tag: 338, type: 3 as const, count: 1, values: [2] }] : []), // unassociated alpha
  ]
  const size = (e: Entry) => e.count * (e.type === 3 ? 2 : e.type === 2 ? 1 : e.type === 5 ? 8 : 4)
  const even = (n: number) => n + (n & 1)
  const ifdSize = 2 + entries.length * 12 + 4
  let extra = 8 + ifdSize
  const extraAt = new Map<number, number>()
  for (const e of entries) if (size(e) > 4) { extraAt.set(e.tag, extra); extra = even(extra + size(e)) }
  const offsets: number[] = []
  let total = extra
  for (const s of strips) { offsets.push(total); total = even(total + s.length) }
  entries.find((e) => e.tag === 273)!.values = offsets

  const buf = new Uint8Array(total)
  const dv = new DataView(buf.buffer)
  buf[0] = 0x49; buf[1] = 0x49; dv.setUint16(2, 42, true); dv.setUint32(4, 8, true)
  dv.setUint16(8, entries.length, true)
  const write = (e: Entry, at: number) => {
    if (typeof e.values === 'string') { for (let i = 0; i < e.values.length; i++) buf[at + i] = e.values.charCodeAt(i); return }
    e.values.forEach((v, i) => {
      if (e.type === 3) dv.setUint16(at + i * 2, v, true)
      else dv.setUint32(at + i * 4, v, true)
    })
  }
  entries.forEach((e, i) => {
    const at = 10 + i * 12
    dv.setUint16(at, e.tag, true); dv.setUint16(at + 2, e.type, true); dv.setUint32(at + 4, e.count, true)
    const ext = extraAt.get(e.tag)
    if (ext === undefined) write(e, at + 8)
    else { dv.setUint32(at + 8, ext, true); write(e, ext) }
  })
  dv.setUint32(10 + entries.length * 12, 0, true) // no further IFD
  strips.forEach((s, i) => buf.set(s, offsets[i]))
  return buf
}
