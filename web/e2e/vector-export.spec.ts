import { readFileSync } from 'node:fs'
import { expect, test, type Locator, type Page } from '@playwright/test'

/** PDF and SVG exports are vector graphics with real text, also for the UpSet plot (which is HTML on the page). Needs no external service. */
async function save(page: Page, button: Locator, format: 'pdf' | 'svg') {
  await button.click()
  const dlg = page.getByTestId('export-image')
  await dlg.locator(`input[name="export-format"][value="${format}"]`).check()
  const [d] = await Promise.all([page.waitForEvent('download'), page.getByRole('button', { name: 'Save image', exact: true }).click()])
  await expect(dlg, 'closes without a note about an image in the PDF').toBeHidden()
  return readFileSync((await d.path())!).toString('latin1')
}

test('expression heatmap and UpSet plot are saved as vector graphics', async ({ page }) => {
  await page.goto('/start?new=1&example=upset')
  await expect(page.locator('.upset-col').first()).toBeVisible({ timeout: 30_000 })
  const upset = page.locator('.modal .export-image-btn:visible').first()
  const svg = await save(page, upset, 'svg')
  expect(svg).not.toContain('foreignObject')
  expect(svg.match(/<text /g)!.length).toBeGreaterThan(4)
  const pdf = await save(page, upset, 'pdf')
  expect(pdf).toContain('/FontFile2')
  expect(pdf).not.toContain('/Subtype /Image')

  await page.goto('/start?new=1&example=bench')
  await expect(page.getByRole('dialog').locator('.js-plotly-plot').first()).toBeVisible({ timeout: 30_000 })
  const bench = await save(page, page.getByRole('dialog').locator('.export-image-btn:visible').first(), 'pdf')
  expect(bench).toContain('/FontFile2')
  expect(bench).not.toContain('/Subtype /Image')
})
