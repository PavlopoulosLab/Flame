import qrcode from 'qrcode-generator'

/**
 * QR codes, made in the browser (qrcode-generator, MIT): a workspace link is the key to its data, so it is never
 * sent to an online QR service. Error correction M (15% of the code can be damaged); the version grows with the text.
 */
export function qrMatrix(text: string): boolean[][] {
  const qr = qrcode(0, 'M')
  qr.addData(text, 'Byte')
  qr.make()
  const n = qr.getModuleCount()
  return Array.from({ length: n }, (_, r) => Array.from({ length: n }, (_, c) => qr.isDark(r, c)))
}

/** The quiet zone around the code, in modules (the QR standard asks for 4). */
export const QR_MARGIN = 4

/** The code as an SVG document: black modules on white, one path, `size` px wide. */
export function qrSvg(text: string, size = 256): string {
  const m = qrMatrix(text)
  const n = m.length + 2 * QR_MARGIN
  let d = ''
  m.forEach((row, r) => row.forEach((dark, c) => { if (dark) d += `M${c + QR_MARGIN} ${r + QR_MARGIN}h1v1h-1z` }))
  return `<svg xmlns="http://www.w3.org/2000/svg" width="${size}" height="${size}" viewBox="0 0 ${n} ${n}" shape-rendering="crispEdges">`
    + `<rect width="${n}" height="${n}" fill="#fff"/><path d="${d}" fill="#000"/></svg>`
}

/** The code as a PNG, `scale` px per module. */
export function qrPng(text: string, scale = 10): Promise<Blob> {
  const m = qrMatrix(text)
  const n = m.length + 2 * QR_MARGIN
  const canvas = document.createElement('canvas')
  canvas.width = canvas.height = n * scale
  const ctx = canvas.getContext('2d')!
  ctx.fillStyle = '#fff'; ctx.fillRect(0, 0, canvas.width, canvas.height)
  ctx.fillStyle = '#000'
  m.forEach((row, r) => row.forEach((dark, c) => { if (dark) ctx.fillRect((c + QR_MARGIN) * scale, (r + QR_MARGIN) * scale, scale, scale) }))
  return new Promise((resolve, reject) => canvas.toBlob((b) => (b ? resolve(b) : reject(new Error('PNG failed'))), 'image/png'))
}
