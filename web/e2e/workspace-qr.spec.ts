import { writeFileSync } from 'node:fs'
import { join } from 'node:path'
import { expect, test } from '@playwright/test'

/**
 * The workspace link as a QR code: from the "Bookmark this link" banner and from the Session dialog (a dialog on a
 * dialog), with PNG and SVG downloads. FLAME_QR_OUT, if set, is a folder that gets the downloads and the link, to
 * check with a QR decoder.
 */
test('workspace link as a QR code', async ({ page }) => {
  const errors: string[] = []
  page.on('pageerror', (e) => errors.push(e.message))
  await page.goto('/start?new=1')
  await page.waitForURL(/\/w\/[0-9a-f]{32}/)
  const url = page.url().replace(/[?#].*$/, '')

  const banner = page.locator('.share-banner')
  await banner.getByRole('button', { name: 'QR code' }).click()
  const dialog = page.getByRole('dialog', { name: 'Workspace link as a QR code' })
  await expect(dialog.getByRole('img', { name: `QR code of ${url}` })).toBeVisible()
  await expect(dialog.locator('.qr-code svg')).toHaveAttribute('viewBox', /^0 0 \d+ \d+$/)
  await expect(dialog).toContainText(url)
  await expect(dialog).toContainText('Anyone who scans the code can view and change this workspace')
  const out = process.env.FLAME_QR_OUT
  for (const kind of ['PNG', 'SVG']) {
    const dl = page.waitForEvent('download')
    await dialog.getByRole('button', { name: `Download ${kind}` }).click()
    const file = await dl
    expect(file.suggestedFilename()).toBe(`flame_workspace_qr.${kind.toLowerCase()}`)
    if (out) await file.saveAs(join(out, file.suggestedFilename()))
  }
  if (out) { writeFileSync(join(out, 'url.txt'), url); await page.screenshot({ path: join(out, 'dialog.png') }) }
  await dialog.getByRole('button', { name: 'Done' }).click()
  await expect(dialog).toBeHidden()

  // Session dialog, Status tab: the same button, on top of that dialog; Escape closes only the QR dialog.
  await page.locator('.session-state').click()
  const session = page.getByRole('dialog').first()
  await session.getByRole('button', { name: 'QR code' }).click()
  await expect(dialog).toBeVisible()
  await page.keyboard.press('Escape')
  await expect(dialog).toBeHidden()
  await expect(session).toBeVisible()
  expect(errors).toEqual([])
})
