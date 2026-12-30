import { expect, test } from '@playwright/test'
import fs from 'node:fs'

// The figure size of the Image dialog, and the gene counts written on a volcano plot.
test('a volcano plot is saved at the chosen size, with its counts', async ({ page }) => {
  await page.goto('/start?new=1&example=volcano')
  const d = page.locator('.modal').first()
  await d.getByRole('button', { name: 'Draw plot' }).click({ timeout: 60_000 })
  await d.locator('.js-plotly-plot').first().waitFor({ timeout: 60_000 })
  await d.getByLabel('Counts on the plot').check()
  await d.locator('.export-image-btn:visible').first().click()
  const x = page.getByTestId('export-image')
  await x.locator('input[name="export-format"][value="svg"]').check()
  await x.getByLabel('Figure width in pixels').fill('480'); await x.getByLabel('Figure height in pixels').fill('460')
  await expect(x.locator('.export-size')).toContainText('480 × 460')
  const [dl] = await Promise.all([page.waitForEvent('download'), page.getByRole('button', { name: 'Save image', exact: true }).click()])
  const svg = fs.readFileSync((await dl.path())!, 'utf8')
  expect(svg).toMatch(/<svg[^>]* width="480" height="460"/)
  expect(svg).toMatch(/Up: \d+/); expect(svg).toMatch(/Down: \d+/)
})
