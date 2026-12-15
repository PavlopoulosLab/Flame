import { useMemo, useState } from 'react'
import { saveBlob, saveText } from '../api/client'
import { qrPng, qrSvg } from '../lib/qr'
import { CopyButton, Modal, Note } from './ui'

/** Links to this computer only (localhost): another device cannot open them. */
export const isLocalUrl = (url: string) => { try { return /^(localhost|127\.\d+\.\d+\.\d+|\[::1\]|0\.0\.0\.0)$/.test(new URL(url).hostname) } catch { return false } }

/** A button that shows a link as a QR code, to open it on a phone or tablet by scanning it; with PNG and SVG downloads. */
export function QrCodeButton({ url, title = 'Workspace link as a QR code', note, fileName = 'flame_workspace_qr' }: {
  url: string; title?: string; note?: string; fileName?: string
}) {
  const [open, setOpen] = useState(false)
  const svg = useMemo(() => (open ? qrSvg(url, 240) : ''), [open, url])
  return (
    <>
      <button type="button" className="btn btn-ghost btn-sm" title="Show the link as a QR code to scan with a phone or tablet" onClick={() => setOpen(true)}>QR code</button>
      {open && (
        <Modal title={title} onClose={() => setOpen(false)}
          footer={<>
            <button type="button" className="btn btn-ghost btn-sm" onClick={() => qrPng(url).then((b) => saveBlob(b, `${fileName}.png`))}>Download PNG</button>
            <button type="button" className="btn btn-ghost btn-sm" onClick={() => saveText(qrSvg(url, 512), `${fileName}.svg`, 'image/svg+xml')}>Download SVG</button>
            <button type="button" className="btn btn-primary btn-sm" onClick={() => setOpen(false)}>Done</button>
          </>}>
          <div className="qr-panel">
            {/* Made in the browser from our own markup: no outside content. */}
            <div className="qr-code" role="img" aria-label={`QR code of ${url}`} dangerouslySetInnerHTML={{ __html: svg }} />
            <p className="muted small">Scan it with a phone or tablet camera to open this workspace there.</p>
            {isLocalUrl(url) && <Note kind="warning">This link points to this computer ({new URL(url).hostname}), so a phone or tablet cannot open it.
              The code works for a Flame server that other devices can reach.</Note>}
            <div className="row wrap qr-url"><code className="share-url">{url}</code><CopyButton text={url} label="Copy link" /></div>
            <p className="muted small">{note ?? 'Anyone who scans the code can view and change this workspace, as with the link itself. Share it only with people who should see your data.'}</p>
          </div>
        </Modal>
      )}
    </>
  )
}
