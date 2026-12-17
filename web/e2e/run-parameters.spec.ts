import { join } from 'node:path'
import { expect, test, type APIRequestContext, type Locator, type Page } from '@playwright/test'

/**
 * The "Parameters" box on the right of every result (online): an ORA run with a background list, a GSEA run,
 * a network-modules analysis (its result window) and a variant analysis.
 * FLAME_PARAMS_OUT, if set, is a folder for screenshots.
 */
test.skip(!process.env.FLAME_ONLINE, 'set FLAME_ONLINE=1 to run')

const out = process.env.FLAME_PARAMS_OUT
const shot = (page: Page, name: string) => (out ? page.screenshot({ path: join(out, name) }) : Promise.resolve())

async function finishedRuns(request: APIRequestContext, headers: Record<string, string>, n: number) {
  let runs: { id: string; paradigm: string }[] = []
  await expect.poll(async () => {
    const all = (await (await request.get('/api/v1/runs', { headers })).json()) as { id: string; status: string; paradigm: string }[]
    runs = all.filter((r) => r.status === 'complete')
    return runs.length
  }, { timeout: 300_000 }).toBe(n)
  return runs
}

/** The value shown under a label of the box. */
const value = (box: Locator, label: string) => box.locator('.params-row').filter({ has: box.page().locator('dt', { hasText: new RegExp(`^${label}$`) }) }).locator('dd')

test('parameters of enrichment runs, an analysis and a variant analysis', async ({ page, request, context }) => {
  test.setTimeout(600_000)
  await context.grantPermissions(['clipboard-read', 'clipboard-write'])
  const ws = (await (await request.post('/api/v1/workspace')).json()).id as string
  const headers = { 'X-Flame-Workspace': ws }
  const text = (await (await request.get('/api/v1/inputs/examples/upload', { headers })).json()).text as string
  const list = await (await request.post('/api/v1/lists', { headers, data: { name: 'Liver tumour genes', text, organismTaxId: 9606 } })).json()
  const genes = text.split(/\s+/).filter(Boolean)
  // A background: the list plus other genes of the ranked example.
  const rankedText = (await (await request.get('/api/v1/inputs/examples/ranked', { headers })).json()).text as string
  const others = rankedText.split('\n').slice(1).map((l) => l.split('\t')[0]).filter(Boolean)
  const bg = await (await request.post('/api/v1/lists', { headers, data: { name: 'Measured genes', ids: [...new Set([...genes, ...others])], organismTaxId: 9606 } })).json()
  const ranked = await (await request.post('/api/v1/lists', { headers, data: { name: 'Dex ranked', text: rankedText, ranked: true, skipFirstRow: true, organismTaxId: 9606 } })).json()

  await request.post('/api/v1/runs', { headers, data: { listId: list.id, tools: ['gprofiler'], datasources: ['KEGG', 'GO:BP'], threshold: 0.05,
    perTool: { gprofiler: { backgroundListId: bg.id, correction: 'fdr' } } } })
  await request.post('/api/v1/runs', { headers, data: { listId: ranked.id, tools: ['clusterprofiler'], datasources: ['HALLMARK'], threshold: 0.05, paradigm: 'GSEA' } })
  const runs = await finishedRuns(request, headers, 2)
  const ora = runs.find((r) => r.paradigm === 'ORA')!, gsea = runs.find((r) => r.paradigm === 'GSEA')!

  const errors: string[] = []
  page.on('pageerror', (e) => errors.push(e.message))

  // ORA: on the right, above the selected terms, open by default.
  await page.goto(`/w/${ws}/runs/${ora.id}/table`)
  const aside = page.getByRole('complementary', { name: 'Selected terms' })
  const box = aside.locator('details.params-box')
  await expect(box).toHaveAttribute('open', '')
  const right = async (a: Locator, b: Locator) => expect((await a.boundingBox())!.x).toBeGreaterThan((await b.boundingBox())!.x + (await b.boundingBox())!.width - 1)
  await right(box, page.locator('.view-area'))
  await expect(value(box, 'Analysis')).toHaveText('Over-representation (ORA)')
  await expect(value(box, 'Tool')).toHaveText('g:Profiler')
  await expect(value(box, 'Input list')).toContainText(`Liver tumour genes · ${genes.length} IDs`)
  await expect(value(box, 'Organism')).toHaveText(/^Homo sapiens/)
  await expect(value(box, 'Background')).toContainText(/^Measured genes · [\d,]+ genes$/)
  await expect(value(box, 'Sources')).toHaveText(/GO:BP/)
  await expect(value(box, 'Significance')).toHaveText('FDR (BH) < 0.05')
  await expect(value(box, 'Significant terms')).toHaveText(/^[\d,]+$/)
  await shot(page, 'params-ora.png')
  await box.getByRole('button', { name: /Copy these parameters/ }).click()
  const copied = await page.evaluate(() => navigator.clipboard.readText())
  expect(copied).toContain('Tool: g:Profiler')
  expect(copied).toMatch(/Background: Measured genes · [\d,]+ genes/)
  await box.getByRole('button', { name: 'All details…' }).click()
  await expect(page.getByRole('dialog', { name: 'Run details' })).toBeVisible()
  await page.keyboard.press('Escape')

  // Folding is remembered on the next results page.
  await box.locator('summary').click()
  await expect(box).not.toHaveAttribute('open', '')

  // GSEA: ranked genes, score type and gene-set sizes, no background.
  await page.goto(`/w/${ws}/runs/${gsea.id}/table`)
  const gbox = page.getByRole('complementary', { name: 'Selected terms' }).locator('details.params-box')
  await expect(gbox).not.toHaveAttribute('open', '')
  await gbox.locator('summary').click()
  await expect(value(gbox, 'Analysis')).toHaveText('Gene set enrichment (GSEA)')
  await expect(value(gbox, 'Ranked list')).toContainText('Dex ranked')
  await expect(value(gbox, 'Ranked genes')).toHaveText(/^[\d,]+, positive and negative scores$/)
  await expect(value(gbox, 'Gene-set size')).toHaveText('10–500 genes')
  await expect(value(gbox, 'Source')).toHaveText('HALLMARK')
  await expect(gbox.locator('dt', { hasText: /^Background$/ })).toHaveCount(0)
  await shot(page, 'params-gsea.png')

  // Network modules: the result window gets the box on its right.
  const task = await (await request.post('/api/v1/analyses', { headers, data: { type: 'modules', listId: list.id, score: 700 } })).json()
  await expect.poll(async () => (await (await request.get(`/api/v1/analyses/${task.id}`, { headers })).json()).status, { timeout: 240_000 }).toBe('complete')
  await page.goto(`/w/${ws}`)
  await page.getByText('Network modules of Liver tumour genes').first().click()
  const dialog = page.getByRole('dialog')
  const tbox = dialog.locator('.task-result > details.params-box')
  await expect(tbox).toBeVisible({ timeout: 30_000 })
  await expect(value(tbox, 'Analysis')).toHaveText('Network modules')
  await expect(value(tbox, 'Input list')).toContainText('Liver tumour genes')
  await expect(value(tbox, 'Network')).toHaveText('STRING functional network')
  await expect(value(tbox, 'Interaction score')).toHaveText('High (≥ 0.700)')
  await expect(value(tbox, 'Network size')).toHaveText(/proteins, .* links/)
  // On the right of the result.
  await right(tbox, dialog.locator('.task-result-main'))
  await shot(page, 'params-modules.png')
  await page.keyboard.press('Escape')

  // Variant analysis.
  const snps = (await (await request.get('/api/v1/inputs/examples/snps', { headers })).json()).text as string
  const va = await (await request.post('/api/v1/variants', { headers, data: { name: 'Example SNPs', text: snps, organismTaxId: 9606 } })).json()
  await expect.poll(async () => (await (await request.get(`/api/v1/variants/${va.id}`, { headers })).json()).status, { timeout: 240_000 }).toBe('complete')
  await page.goto(`/w/${ws}/variants/${va.id}`)
  const vbox = page.locator('.variants-layout .variants-params details.params-box')
  await right(vbox, page.locator('.variants-main'))
  if (!(await vbox.evaluate((e) => (e as HTMLDetailsElement).open))) await vbox.locator('summary').click()
  await expect(vbox).toHaveAttribute('open', '')
  await expect(value(vbox, 'Analysis')).toBeVisible()
  await expect(value(vbox, 'Analysis')).toHaveText('Variant annotation')
  await expect(value(vbox, 'Input')).toContainText('Example SNPs')
  await expect(value(vbox, 'Organism')).toContainText('(GRCh38)')
  await expect(value(vbox, 'Annotated')).toHaveText(/^[\d,]+ of [\d,]+/)
  await shot(page, 'params-variants.png')

  expect(errors).toEqual([])
})
