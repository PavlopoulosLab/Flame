import type { ReadSheet } from './xlsxRead'

/**
 * Minimal reader for old Excel .xls workbooks (BIFF8, Excel 97–2003): the text of every cell,
 * sheet by sheet. The file is an OLE compound document holding a "Workbook" stream of records;
 * shared strings, inline strings, numbers (also RK / MULRK), booleans and the cached results of
 * formulas are read. Styles, dates (shown as their serial number) and charts are not. No DOM.
 */

const ENDOFCHAIN = 0xfffffffe
const FREESECT = 0xffffffff

/** Streams of an OLE compound file (CFB), by name. */
function cfbStreams(b: Uint8Array): Map<string, Uint8Array> {
  const dv = new DataView(b.buffer, b.byteOffset, b.byteLength)
  const u32 = (o: number) => dv.getUint32(o, true)
  const u16 = (o: number) => dv.getUint16(o, true)
  const ssz = 1 << u16(0x1e), msz = 1 << u16(0x20)
  const sec = (n: number) => (n + 1) * ssz   // the header fills sector "-1" (512 bytes, or padded to 4096)
  // FAT sectors: 109 in the header, the rest in the DIFAT chain.
  const fatSecs: number[] = []
  for (let i = 0; i < 109; i++) { const s = u32(0x4c + i * 4); if (s !== FREESECT) fatSecs.push(s) }
  let difat = u32(0x44), guard = 0
  while (difat !== ENDOFCHAIN && difat !== FREESECT && guard++ < 10_000) {
    const o = sec(difat)
    for (let i = 0; i < ssz / 4 - 1; i++) { const s = u32(o + i * 4); if (s !== FREESECT) fatSecs.push(s) }
    difat = u32(o + ssz - 4)
  }
  const fat: number[] = []
  for (const s of fatSecs) { const o = sec(s); for (let i = 0; i < ssz / 4; i++) fat.push(u32(o + i * 4)) }
  const chain = (start: number, next: number[]) => {
    const out: number[] = []
    for (let s = start; s !== ENDOFCHAIN && s !== FREESECT && s < next.length && out.length <= next.length; s = next[s]) out.push(s)
    return out
  }
  const read = (start: number, size: number) => {
    const out = new Uint8Array(chain(start, fat).length * ssz)
    chain(start, fat).forEach((s, i) => out.set(b.subarray(sec(s), sec(s) + ssz), i * ssz))
    return size >= 0 ? out.subarray(0, size) : out
  }
  const dir = read(u32(0x30), -1)
  const ddv = new DataView(dir.buffer, dir.byteOffset, dir.byteLength)
  const entries: { name: string; type: number; start: number; size: number }[] = []
  for (let o = 0; o + 128 <= dir.length; o += 128) {
    const len = ddv.getUint16(o + 64, true)
    let name = ''
    for (let i = 0; i + 2 < len && i < 64; i += 2) name += String.fromCharCode(ddv.getUint16(o + i, true))
    entries.push({ name, type: dir[o + 66], start: ddv.getUint32(o + 116, true), size: ddv.getUint32(o + 120, true) })
  }
  const root = entries.find((e) => e.type === 5)
  const cutoff = u32(0x38)
  const miniFat: number[] = []
  const mf = read(u32(0x3c), -1)
  const mdv = new DataView(mf.buffer, mf.byteOffset, mf.byteLength)
  for (let i = 0; i + 4 <= mf.length; i += 4) miniFat.push(mdv.getUint32(i, true))
  const mini = root ? read(root.start, root.size) : new Uint8Array()
  const out = new Map<string, Uint8Array>()
  for (const e of entries) {
    if (e.type !== 2) continue
    if (e.size < cutoff) {
      const secs = chain(e.start, miniFat)
      const buf = new Uint8Array(secs.length * msz)
      secs.forEach((s, i) => buf.set(mini.subarray(s * msz, s * msz + msz), i * msz))
      out.set(e.name, buf.subarray(0, e.size))
    } else out.set(e.name, read(e.start, e.size))
  }
  return out
}

/**
 * Record data that may run on into CONTINUE records. Character data split across a CONTINUE
 * boundary restarts with a new option byte (8- or 16-bit characters), so strings are read here.
 */
class Pieces {
  private data: Uint8Array
  private ends: number[]
  private starts: Set<number>
  pos = 0
  constructor(parts: Uint8Array[]) {
    this.data = new Uint8Array(parts.reduce((s, p) => s + p.length, 0))
    this.ends = []
    let at = 0
    for (const p of parts) { this.data.set(p, at); at += p.length; this.ends.push(at) }
    this.starts = new Set(this.ends.slice(0, -1))   // where each CONTINUE record's data begins
  }
  get left() { return this.data.length - this.pos }
  u8() { return this.data[this.pos++] }
  u16() { const v = this.data[this.pos] | (this.data[this.pos + 1] << 8); this.pos += 2; return v }
  u32() { const v = (this.data[this.pos] | (this.data[this.pos + 1] << 8) | (this.data[this.pos + 2] << 16) | (this.data[this.pos + 3] << 24)) >>> 0; this.pos += 4; return v }
  skip(n: number) { this.pos += n }
  private boundary() { return this.ends.find((e) => e > this.pos) ?? this.data.length }
  /** `cch` characters; `flags` bit 0 = 16-bit characters. */
  chars(cch: number, flags: number) {
    let s = '', wide = flags & 1
    while (cch > 0 && this.pos < this.data.length) {
      if (this.starts.has(this.pos)) wide = this.u8() & 1   // characters run on into a CONTINUE: it starts with a new option byte
      const end = this.boundary()
      const fit = Math.min(cch, Math.floor((end - this.pos) / (wide ? 2 : 1)))
      if (fit <= 0) { this.pos = end; continue }
      for (let i = 0; i < fit; i++) s += String.fromCharCode(wide ? this.u16() : this.u8())
      cch -= fit
    }
    return s
  }
  /** XLUnicodeRichExtendedString (shared strings) or XLUnicodeString (16-bit length). */
  richString() {
    const cch = this.u16(), flags = this.u8()
    const runs = flags & 8 ? this.u16() : 0
    const ext = flags & 4 ? this.u32() : 0
    const s = this.chars(cch, flags)
    this.skip(runs * 4 + ext)
    return s
  }
}

const f64 = (b: Uint8Array, o: number) => new DataView(b.buffer, b.byteOffset + o, 8).getFloat64(0, true)
/** An RK number: an integer or the high 30 bits of a double, optionally divided by 100. */
function rk(v: number) {
  let n: number
  if (v & 2) n = v >> 2
  else { const dv = new DataView(new ArrayBuffer(8)); dv.setUint32(4, (v & 0xfffffffc) >>> 0, true); n = dv.getFloat64(0, true) }
  return v & 1 ? n / 100 : n
}
const num = (n: number) => (Number.isInteger(n) ? String(n) : String(Number(n.toPrecision(15))))

export function readXls(bytes: Uint8Array): ReadSheet[] {
  let streams: Map<string, Uint8Array>
  try { streams = cfbStreams(bytes) } catch { throw new Error('This .xls file could not be opened (it may be damaged).') }
  const wb = streams.get('Workbook')
  if (!wb) {
    if (streams.has('Book')) throw new Error('This .xls file is from Excel 95 or older, which cannot be read here. Save it as .xlsx or .csv and upload that.')
    if (streams.has('EncryptedPackage')) throw new Error('This Excel file is password-protected. Remove the password, save it again and upload that.')
    throw new Error('This file is not an Excel workbook.')
  }
  const dv = new DataView(wb.buffer, wb.byteOffset, wb.byteLength)
  // All records, with any CONTINUE records joined to the record before them.
  interface Rec { type: number; at: number; parts: Uint8Array[] }
  const recs: Rec[] = []
  for (let o = 0; o + 4 <= wb.length;) {
    const type = dv.getUint16(o, true), len = dv.getUint16(o + 2, true)
    const data = wb.subarray(o + 4, o + 4 + len)
    if (type === 0x003c && recs.length) recs[recs.length - 1].parts.push(data)
    else recs.push({ type, at: o, parts: [data] })
    o += 4 + len
  }
  if (recs.some((r) => r.type === 0x002f)) throw new Error('This Excel file is password-protected. Remove the password, save it again and upload that.')
  const shared: string[] = []
  const sheetsAt: { name: string; pos: number }[] = []
  for (const r of recs) {
    if (r.type === 0x00fc) {          // SST
      const p = new Pieces(r.parts)
      p.skip(4); const n = p.u32()
      for (let i = 0; i < n && p.left > 0; i++) shared.push(p.richString())
    } else if (r.type === 0x0085) {   // BOUNDSHEET: offset, visibility, type, name
      const d = r.parts[0], ddv = new DataView(d.buffer, d.byteOffset, d.byteLength)
      if (d[5] !== 0) continue        // not a worksheet (chart, macro sheet)
      const p = new Pieces([d.subarray(6)])
      const cch = p.u8(), flags = p.u8()
      sheetsAt.push({ name: p.chars(cch, flags) || `Sheet${sheetsAt.length + 1}`, pos: ddv.getUint32(0, true) })
    }
  }
  if (!sheetsAt.length) throw new Error('This .xls file has no worksheets.')
  const index = new Map(recs.map((r, i) => [r.at, i]))
  return sheetsAt.map(({ name, pos }) => {
    const rows: string[][] = []
    const set = (row: number, col: number, text: string) => { if (text === '') return; (rows[row] ??= [])[col] = text }
    let pendingFormula: [number, number] | null = null
    for (let i = (index.get(pos) ?? recs.length) + 1; i < recs.length && recs[i].type !== 0x000a; i++) {
      const r = recs[i], d = r.parts[0]
      if (d.length < 6 && r.type !== 0x0207) continue
      const rdv = new DataView(d.buffer, d.byteOffset, d.byteLength)
      const row = rdv.getUint16(0, true), col = rdv.getUint16(2, true)
      switch (r.type) {
        case 0x00fd: set(row, col, shared[rdv.getUint32(6, true)] ?? ''); break                 // LABELSST
        case 0x0203: set(row, col, num(f64(d, 6))); break                                       // NUMBER
        case 0x027e: set(row, col, num(rk(rdv.getUint32(6, true)))); break                      // RK
        case 0x00bd: {                                                                          // MULRK
          const n = (d.length - 6) / 6
          for (let k = 0; k < n; k++) set(row, col + k, num(rk(rdv.getUint32(4 + k * 6 + 2, true))))
          break
        }
        case 0x0204: case 0x00d6: { const p = new Pieces([d.subarray(6), ...r.parts.slice(1)]); set(row, col, p.richString()); break } // LABEL, RSTRING
        case 0x0205: if (d[7] === 0) set(row, col, d[6] ? 'TRUE' : 'FALSE'); break             // BOOLERR (errors left empty)
        case 0x0006: {                                                                          // FORMULA: its cached result
          if (d[12] === 0xff && d[13] === 0xff) {
            if (d[6] === 0) pendingFormula = [row, col]                                         // the text follows in STRING
            else if (d[6] === 1) set(row, col, d[8] ? 'TRUE' : 'FALSE')
          } else set(row, col, num(f64(d, 6)))
          break
        }
        case 0x0207: if (pendingFormula) { set(...pendingFormula, new Pieces(r.parts).richString()); pendingFormula = null } break // STRING
      }
    }
    return { name, rows: Array.from(rows, (r) => Array.from(r ?? [], (c) => c ?? '')) }
  })
}
