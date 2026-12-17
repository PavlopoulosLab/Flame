import { join } from 'node:path'
import { expect, test, type APIRequestContext, type Page } from '@playwright/test'

/**
 * Lollipop plot of a run's results (g:Profiler, KEGG and GO:BP; online): sticks and heads drawn, the toolbar options,
 * a click selects the term, one plot per source, the Image export, and the up & down figure of a pair of lists.
 * FLAME_LOLLIPOP_OUT, if set, is a folder for screenshots.
 */
test.skip(!process.env.FLAME_ONLINE, 'set FLAME_ONLINE=1 to run')

const out = process.env.FLAME_LOLLIPOP_OUT
const shot = (page: Page, name: string) => (out ? page.screenshot({ path: join(out, name), fullPage: true }) : Promise.resolve())

async function finished(request: APIRequestContext, headers: Record<string, string>, n: number) {
  let ids: string[] = []
  await expect.poll(async () => {
    const runs = (await (await request.get('/api/v1/runs', { headers })).json()) as { id: string; status: string }[]
    ids = runs.filter((r) => r.status === 'complete').map((r) => r.id)
    return ids.length
  }, { timeout: 180_000 }).toBe(n)
  return ids
}

test('lollipop plot of one run', async ({ page, request }) => {
  test.setTimeout(240_000)
  const ws = (await (await request.post('/api/v1/workspace')).json()).id as string
  const headers = { 'X-Flame-Workspace': ws }
  const text = (await (await request.get('/api/v1/inputs/examples/upload', { headers })).json()).text
  const list = await (await request.post('/api/v1/lists', { headers, data: { name: 'Liver tumour genes', text, organismTaxId: 9606 } })).json()
  await request.post('/api/v1/runs', { headers, data: { listId: list.id, tools: ['gprofiler'], datasources: ['KEGG', 'GO:BP'], threshold: 0.05 } })
  const [runId] = await finished(request, headers, 1)

  const errors: string[] = []
  page.on('pageerror', (e) => errors.push(e.message))
  await page.goto(`/w/${ws}/runs/${runId}/lollipop`)
  const plot = page.locator('.plot').first()
  await expect(plot.locator('.barlayer .point').first()).toBeAttached({ timeout: 60_000 })   // sticks
  await expect(plot.locator('.scatterlayer .point').first()).toBeAttached()                  // heads
  expect(await plot.locator('.scatterlayer .point').count()).toBe(20)
  await expect(page.getByRole('combobox', { name: 'Stick length' })).toHaveValue('geneRatio')   // as the dot plot's x axis
  await expect(plot).toContainText('Gene ratio')
  await expect(plot).toContainText('−log10 p')   // colour bar
  await expect(plot.locator('.annotation-text', { hasText: /^Genes$/ })).toHaveCount(1)   // size legend
  await shot(page, 'lollipop-default.png')

  // Same terms in the same order as the dot plot (one ranking, one x axis), and a new ranking applies to both.
  await expect(page.getByRole('combobox').filter({ has: page.locator('option[value="-log10Pvalue"]') }).first()).toHaveValue('-log10Pvalue')
  const rowsOf = async () => (await page.locator('.plot').first().locator('.ytick text').allTextContents()).map((x) => x.replace(/\u200b/g, ''))
  const lollipopRows = await rowsOf()
  await page.getByRole('navigation', { name: 'Result views' }).getByRole('button', { name: 'Dotplot', exact: true }).click()
  await expect(page.locator('.plot').first().locator('.scatterlayer .point').first()).toBeAttached({ timeout: 60_000 })
  await expect.poll(rowsOf).toEqual(lollipopRows)
  const by = page.getByRole('combobox').filter({ has: page.locator('option[value="-log10Pvalue"]') }).first()
  await by.selectOption('Gene Ratio')
  await expect.poll(rowsOf).not.toEqual(lollipopRows)
  const dotRows = await rowsOf()
  await page.getByRole('navigation', { name: 'Result views' }).getByRole('button', { name: 'Lollipop plot', exact: true }).click()
  await expect(by).toHaveValue('Gene Ratio')
  await expect.poll(rowsOf).toEqual(dotRows)
  // Stick length and the dot plot's x axis are one setting; so is the significance palette.
  await page.getByRole('combobox', { name: 'Stick length' }).selectOption('foldEnrichment')
  await page.getByRole('combobox', { name: 'Lollipop colours' }).selectOption('Viridis')
  await page.getByRole('navigation', { name: 'Result views' }).getByRole('button', { name: 'Dotplot', exact: true }).click()
  await expect(page.locator('.toolbar label', { hasText: 'X axis' }).locator('select')).toHaveValue('foldEnrichment')
  await expect(page.locator('.toolbar label', { hasText: 'Colours' }).locator('select')).toHaveValue('Viridis')
  const dotRowsFe = await rowsOf()
  await page.getByRole('navigation', { name: 'Result views' }).getByRole('button', { name: 'Lollipop plot', exact: true }).click()
  await expect.poll(rowsOf).toEqual(dotRowsFe)

  // A click on a head selects its term.
  await plot.locator('.scatterlayer .point').last().click({ force: true })
  await expect(page.getByRole('complementary', { name: 'Selected terms' })).toContainText(/1 term|selected/i)

  // Options: stick length, colours, heads, sticks.
  await page.getByRole('combobox', { name: 'Stick length' }).selectOption('geneRatio')
  await expect(plot).toContainText('Gene ratio')
  await page.getByRole('combobox', { name: 'Lollipop colours' }).selectOption('source')
  await expect(plot.locator('.scatterlayer .point').first()).toBeAttached()   // one source among the top 20: no legend needed
  await page.getByRole('combobox', { name: 'Lollipop colours' }).selectOption('single')
  await page.getByRole('combobox', { name: 'Head size' }).selectOption('fixed')
  await page.getByRole('combobox', { name: 'Stick colour' }).selectOption('grey')
  await expect(plot.locator('.annotation-text', { hasText: /^Genes$/ })).toHaveCount(0)   // no size legend
  await page.getByRole('combobox', { name: 'Lollipop colours' }).selectOption('Viridis')
  await page.getByRole('combobox', { name: 'Stick length' }).selectOption('log10p')
  await expect(plot).toContainText('−log10 p-value')

  // Colours and Text buttons, and the Image export, as on every plot.
  await expect(page.getByRole('button', { name: /Colours/ }).first()).toBeVisible()
  await expect(page.getByRole('button', { name: /Text/ }).first()).toBeVisible()
  await page.locator('.plot-tools').first().getByRole('button', { name: /Image/ }).click()
  await expect(page.getByRole('dialog').filter({ hasText: /PNG/ }).first()).toBeVisible()
  await page.keyboard.press('Escape')

  // One plot per source.
  await page.getByRole('radio', { name: 'One plot per source' }).click()
  await expect(page.locator('.source-plot')).toHaveCount(2, { timeout: 60_000 })
  await expect(page.locator('.source-plot .scatterlayer .point').first()).toBeAttached()
  await shot(page, 'lollipop-per-source.png')
  expect(errors).toEqual([])
})

test('lollipop plot of up- and down-regulated genes', async ({ page, request }) => {
  test.setTimeout(300_000)
  const ws = (await (await request.post('/api/v1/workspace')).json()).id as string
  const headers = { 'X-Flame-Workspace': ws }
  const de = await (await request.get('/api/v1/inputs/examples/de_lists', { headers })).json()
  const ids: string[] = []
  for (const d of ['up', 'down'] as const) {
    const l = await (await request.post('/api/v1/lists', { headers, data: { name: `Dex ${d}`, ids: de[d], organismTaxId: 9606, meta: { direction: d, pairId: 'dex1' } } })).json()
    ids.push(l.id)
    await request.post('/api/v1/runs', { headers, data: { listId: l.id, tools: ['gprofiler'], datasources: ['GO:BP'], threshold: 0.05 } })
  }
  await finished(request, headers, 2)
  const runs = (await (await request.get('/api/v1/runs', { headers })).json()) as { id: string; listId: string }[]
  const upRun = runs.find((r) => r.listId === ids[0])!

  const errors: string[] = []
  page.on('pageerror', (e) => errors.push(e.message))
  await page.goto(`/w/${ws}/runs/${upRun.id}/lollipop`)
  const plot = page.locator('.plot').first()
  await expect(plot.locator('.scatterlayer .point').first()).toBeAttached({ timeout: 60_000 })
  await expect(page.getByRole('combobox', { name: 'Lollipop colours' })).toHaveValue('direction')
  await expect(plot).toContainText('Up-regulated genes')
  await expect(plot).toContainText('Down-regulated genes')
  await expect(plot).toContainText('down-regulated ← 0 → up-regulated')
  await shot(page, 'lollipop-up-down.png')
  await page.getByRole('radio', { name: 'Two panels' }).click()
  await expect(page.locator('.source-plot')).toHaveCount(2, { timeout: 60_000 })
  expect(errors).toEqual([])
})
