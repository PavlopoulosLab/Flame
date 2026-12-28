/**
 * SVG figure → one-page vector PDF (jsPDF + svg2pdf.js). Text stays text, in Liberation Sans (the metric twin of
 * Arial, embedded), so the file looks the same everywhere. Loaded only when a PDF is saved.
 */
import { jsPDF } from 'jspdf'
import { svg2pdf } from 'svg2pdf.js'
import { svgSize } from './imageExport'

const FONT = 'LiberationSans'
type Face = 'normal' | 'bold' | 'italic' | 'bolditalic'
const FILES: Record<Face, string> = { normal: 'Regular', bold: 'Bold', italic: 'Italic', bolditalic: 'BoldItalic' }
const fonts = new Map<Face, Promise<string>>()

/** A font file as base64, fetched once. */
function loadFont(face: Face) {
  let p = fonts.get(face)
  if (!p) {
    p = fetch(`${import.meta.env.BASE_URL}fonts/LiberationSans-${FILES[face]}.ttf`).then(async (r) => {
      if (!r.ok || /html/.test(r.headers.get('content-type') ?? '')) throw new Error('the PDF font could not be loaded')
      const buffer = await r.arrayBuffer(), b = new Uint8Array(buffer)
      // svg2pdf measures text in the page to place centred and right-aligned labels: the page needs the same font.
      document.fonts.add(await new FontFace(FONT, buffer, { weight: face.startsWith('bold') ? 'bold' : 'normal', style: face.endsWith('italic') ? 'italic' : 'normal' }).load())
      let s = ''
      for (let i = 0; i < b.length; i += 0x8000) s += String.fromCharCode(...b.subarray(i, i + 0x8000))
      return btoa(s)
    })
    p.catch(() => fonts.delete(face)) // try again next time
    fonts.set(face, p)
  }
  return p
}

/** Font style of an element, from its own or an ancestor's attribute or inline style. */
function inherited(el: Element, prop: string): string {
  for (let e: Element | null = el; e; e = e.parentElement) {
    const v = (e as SVGElement).style?.getPropertyValue(prop) || e.getAttribute(prop)
    if (v) return v
  }
  return ''
}
export const faceOf = (weight: string, style: string): Face => {
  const bold = weight === 'bold' || weight === 'bolder' || Number(weight) >= 600, italic = /italic|oblique/.test(style)
  return bold ? (italic ? 'bolditalic' : 'bold') : italic ? 'italic' : 'normal'
}

/** Set the text in the PDF font, and draw text outlines (paint-order: stroke) as a stroked copy under the letters. */
export function prepareText(root: Element): Set<Face> {
  const faces = new Set<Face>()
  root.querySelectorAll('text, tspan').forEach((el) => {
    const e = el as SVGElement
    const face = faceOf(inherited(e, 'font-weight'), inherited(e, 'font-style'))
    faces.add(face)
    const set: [string, string][] = [['font-family', FONT], ['font-weight', face.startsWith('bold') ? 'bold' : 'normal'], ['font-style', face.endsWith('italic') ? 'italic' : 'normal']]
    set.forEach(([k, v]) => { e.style.removeProperty(k); e.setAttribute(k, v) })
  })
  root.querySelectorAll('text').forEach((el) => {
    // Zero-width spaces only keep equal axis labels apart; the PDF font has no glyph for them.
    el.querySelectorAll('*').forEach((c) => { c.childNodes.forEach((t) => { if (t.nodeType === 3) t.textContent = (t.textContent ?? '').replace(/\u200b/g, '') }) })
    el.childNodes.forEach((t) => { if (t.nodeType === 3) t.textContent = (t.textContent ?? '').replace(/\u200b/g, '') })
    // Vertically centred text: moved down to its baseline here (as browsers draw it), which the PDF library does only roughly.
    if (/^(central|middle)$/.test(inherited(el, 'dominant-baseline'))) {
      const shift = (parseFloat(inherited(el, 'font-size')) || 16) * (inherited(el, 'dominant-baseline') === 'central' ? 0.35 : 0.26)
      ;[el, ...el.querySelectorAll('tspan')].forEach((c) => {
        ;(c as SVGElement).style.removeProperty('dominant-baseline')
        c.setAttribute('dominant-baseline', 'auto')
        if (c === el || c.hasAttribute('y')) c.setAttribute('y', String((parseFloat(c.getAttribute('y') ?? '0') || 0) + shift))
      })
    }
    if (!/stroke/.test(inherited(el, 'paint-order')) || !(parseFloat(inherited(el, 'stroke-width')) > 0) || /^(none)?$/.test(inherited(el, 'stroke'))) return
    const under = el.cloneNode(true) as SVGElement
    ;[under, ...under.querySelectorAll('*')].forEach((c) => c.removeAttribute('id'))
    el.parentNode!.insertBefore(under, el)
    ;(el as SVGElement).style.setProperty('stroke', 'none')
  })
  return faces
}

export async function svgToPdf(svg: string): Promise<Blob> {
  const root = new DOMParser().parseFromString(svg, 'image/svg+xml').documentElement
  if (root.localName !== 'svg' || root.querySelector('parsererror')) throw new Error('the figure is not valid SVG')
  if (root.querySelector('foreignObject')) throw new Error('the figure holds HTML')
  const { w, h } = svgSize(svg)
  if (!(w > 0 && h > 0)) throw new Error('the figure has no size')
  const faces = prepareText(root)
  const W = w * 0.75, H = h * 0.75 // points: 96 px = 1 in
  const doc = new jsPDF({ unit: 'pt', format: [W, H], orientation: W > H ? 'landscape' : 'portrait', compress: true, putOnlyUsedFonts: true })
  const data = await Promise.all([...faces].map(async (f) => [f, await loadFont(f)] as const))
  data.forEach(([f, b64]) => {
    doc.addFileToVFS(`${FONT}-${FILES[f]}.ttf`, b64)
    doc.addFont(`${FONT}-${FILES[f]}.ttf`, FONT, f.startsWith('bold') ? (f === 'bold' ? 'normal' : 'italic') : f, f.startsWith('bold') ? 'bold' : 'normal')
  })
  // A letter the font does not have would be drawn as an empty box.
  const text = new Set([...root.querySelectorAll('text')].map((t) => t.textContent ?? '').join(''))
  if (data.length) {
    doc.setFont(FONT, data[0][0].endsWith('italic') ? 'italic' : 'normal', data[0][0].startsWith('bold') ? 'bold' : 'normal')
    const font = doc.getFont() as unknown as { metadata: { characterToGlyph: (c: number) => number } }
    const missing = [...text].filter((c) => /\S/.test(c) && !font.metadata.characterToGlyph(c.codePointAt(0)!))
    if (missing.length) throw new Error(`the PDF font has no ${missing.slice(0, 5).map((c) => `“${c}”`).join(', ')}`)
  }
  await svg2pdf(root, doc, { x: 0, y: 0, width: W, height: H })
  return doc.output('blob')
}
