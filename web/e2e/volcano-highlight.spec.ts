import { readFileSync } from 'node:fs'
import { expect, test, type Page } from '@playwright/test'

/**
 * Highlighted genes on the volcano: typed names and a lasso selection go into groups, each with its
 * own style and labels, and the downloaded image shows them (even when selection highlighting is
 * left out). Uses the built-in liver tumour vs normal example.
 */
const OUT = process.env.FLAME_EXPORT_OUT

async function openVolcano(page: Page) {
  await page.goto('/start?new=1&example=volcano')
  await page.waitForURL(/\/w\/[0-9a-f]{32}/)
  const dialog = page.getByRole('dialog')
  await dialog.getByRole('button', { name: 'Draw plot' }).click({ timeout: 30_000 })
  await expect(dialog.locator('.js-plotly-plot').first()).toBeVisible({ timeout: 30_000 })
  return dialog
}

/** The volcano's traces as Plotly holds them. */
const traces = (page: Page) => page.evaluate(() => {
  const gd = document.querySelector('.modal .js-plotly-plot') as unknown as { data: { name?: string; meta?: string; customdata?: string[]; marker?: { color?: unknown; symbol?: string; size?: number } }[]; layout: { annotations?: { text: string; name?: string }[] } }
  return { data: gd.data.map((t) => ({ name: t.name, meta: t.meta, n: t.customdata?.length ?? 0, color: t.marker?.color, symbol: t.marker?.symbol, size: t.marker?.size })),
    labels: (gd.layout.annotations ?? []).filter((a) => a.name?.startsWith('highlight:')).map((a) => a.text) }
})

test('highlight genes by name and by lasso, style them, and download the figure', async ({ page }) => {
  const errors: string[] = []
  page.on('pageerror', (e) => errors.push(e.message))
  const dialog = await openVolcano(page)
  const panel = dialog.getByRole('region', { name: 'Highlight genes' })
  await expect(panel).toBeVisible()

  // Typed names (any case), one unknown.
  await panel.getByLabel('Gene names to highlight').fill('clec4m, GDF2 bmp10 NOTAGENE')
  await panel.getByRole('button', { name: 'Add', exact: true }).click()
  await expect(panel.getByRole('status')).toContainText('Added 3 genes')
  await expect(panel.getByRole('status')).toContainText('NOTAGENE')
  let t = await traces(page)
  // No group made: one set of highlighted genes, with their names printed.
  await expect(panel.getByLabel('Group to add genes to')).toHaveCount(0)
  await expect(panel.getByRole('button', { name: 'Style…' })).toBeVisible()
  const g1 = t.data.find((x) => x.name === 'Highlighted genes')!
  expect(g1).toMatchObject({ meta: 'flame-own-colours', n: 3 })
  expect(t.labels.sort()).toEqual(['BMP10', 'CLEC4M', 'GDF2'])

  // Style: rename, colour by hex, shape and size.
  await panel.getByLabel('Group name (legend)').fill('Liver endothelium')
  await panel.getByRole('button', { name: 'Style…' }).click()
  await panel.getByLabel('Liver endothelium: shape').selectOption('diamond')
  await panel.getByLabel('Liver endothelium: Size').first().fill('16')
  await panel.getByRole('button', { name: 'Liver endothelium fill: colour' }).first().click()
  await page.getByLabel('Liver endothelium fill: R').fill('0')
  await page.getByLabel('Liver endothelium fill: G').fill('170')
  await page.getByLabel('Liver endothelium fill: B').fill('85')
  await panel.getByRole('heading', { name: 'Highlight genes in the figure' }).click() // close the picker
  t = await traces(page)
  expect(t.data.find((x) => x.name === 'Liver endothelium')).toMatchObject({ color: '#00aa55', symbol: 'diamond', size: 16 })

  // Lasso on the plot: up-regulated corner, into a new group.
  await dialog.getByRole('radio', { name: /Lasso/ }).click()
  const box = (await dialog.locator('.js-plotly-plot .nsewdrag').first().boundingBox())!
  const at = (fx: number, fy: number) => [box.x + box.width * fx, box.y + box.height * fy] as const
  await page.mouse.move(...at(0.75, 0.25))
  await page.mouse.down()
  for (const [fx, fy] of [[0.99, 0.25], [0.99, 0.98], [0.75, 0.98], [0.75, 0.26]] as const) await page.mouse.move(...at(fx, fy), { steps: 8 })
  await page.mouse.up()
  const addSel = panel.getByRole('button', { name: /^Add selected \((\d[\d,]*)\)/ })
  await expect(addSel).toBeEnabled()
  const n = Number((await addSel.innerText()).match(/\(([\d,]+)\)/)![1].replace(/,/g, ''))
  expect(n).toBeGreaterThan(0)
  await panel.getByRole('button', { name: '+ New group' }).click()
  await expect(panel.getByLabel('Group to add genes to')).toHaveValue(/.+/) // the user's new group is the target
  await addSel.click()
  t = await traces(page)
  expect(t.data.find((x) => x.name === 'Group 2')?.n).toBeGreaterThanOrEqual(n)
  expect(t.labels.length).toBeGreaterThan(3) // lasso genes are labelled too

  // Fade the other genes; the generic Colours button does not list highlight groups.
  await panel.getByLabel('Opacity of the genes not highlighted').fill('0.2')
  const colours = dialog.getByRole('button', { name: /Colours/ }).first()
  await colours.click()
  await expect(page.getByRole('dialog', { name: 'Chart colours' })).toContainText('Up-regulated')
  await expect(page.getByRole('dialog', { name: 'Chart colours' })).not.toContainText('Liver endothelium')
  await colours.click() // Escape would close the whole selector

  // Halos on every label by default.
  await expect(panel.getByLabel('Label halos')).toBeChecked()

  // Download: SVG without selection highlighting still has the highlighted genes and their labels.
  await dialog.locator('.export-image-btn:visible').first().click()
  const exp = page.getByTestId('export-image')
  await exp.locator('input[name="export-format"][value="svg"]').check()
  const plain = exp.getByLabel('Leave out selection and search highlighting')
  if (await plain.count()) await plain.setChecked(true)
  const [download] = await Promise.all([page.waitForEvent('download'), page.getByRole('button', { name: 'Save image', exact: true }).click()])
  const svg = readFileSync((await download.path())!, 'utf8')
  if (OUT) await download.saveAs(`${OUT}/volcano-highlight.svg`)
  expect(svg).toContain('rgb(0, 170, 85)')
  expect(svg).toContain('paint-order: stroke fill') // halos as real outlines, not a CSS text-shadow
  expect(svg).not.toContain('text-shadow')
  for (const g of ['CLEC4M', 'GDF2', 'BMP10', 'Liver endothelium']) expect(svg).toContain(g)

  // Kept for the session: reopening the selector shows the groups again.
  const again = await openVolcano(page)
  await expect(again.getByRole('region', { name: 'Highlight genes' }).getByLabel('Group name (legend)').first()).toHaveValue('Liver endothelium')
  expect(errors).toEqual([])
})
