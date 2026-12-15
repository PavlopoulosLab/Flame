import { expect, test } from '@playwright/test'

/**
 * Compare: a KEGG term opens the KEGG map with the genes of the compared runs, coloured by the runs that found them,
 * from the "● map" badge on the term ID in the table, and in the Selected panel, which lists the maps below the term's
 * genes as a run's own results do, with one map per run.
 * Two g:Profiler runs (KEGG) on two draws of the built-in gene-list example (online).
 */
test('KEGG maps of a compared term', async ({ page, request, context }) => {
  test.setTimeout(240_000)
  const ws = (await (await request.post('/api/v1/workspace')).json()).id as string
  const headers = { 'X-Flame-Workspace': ws }
  const runIds: string[] = []
  for (const name of ['A', 'B']) {
    const text = (await (await request.get('/api/v1/inputs/examples/upload', { headers })).json()).text
    const list = await (await request.post('/api/v1/lists', { headers, data: { name, text, organismTaxId: 9606 } })).json()
    await request.post('/api/v1/runs', { headers, data: { listId: list.id, tools: ['gprofiler'], datasources: ['KEGG'], threshold: 0.05 } })
  }
  await expect.poll(async () => {
    const runs = (await (await request.get('/api/v1/runs', { headers })).json()) as { id: string; status: string }[]
    runIds.splice(0, runIds.length, ...runs.filter((r) => r.status === 'complete').map((r) => r.id))
    return runIds.length
  }, { timeout: 180_000 }).toBe(2)

  const errors: string[] = []
  page.on('pageerror', (e) => errors.push(e.message))
  await page.goto(`/w/${ws}/compare?runs=${runIds.join(',')}`)
  const row = page.locator('.compare-table tr', { hasText: 'Cell cycle' }).first()
  await expect(row).toBeVisible({ timeout: 60_000 })
  const popup = context.waitForEvent('page')
  await row.locator('.kegg-link').click()
  const kegg = await popup
  await kegg.waitForURL(/kegg\.jp\/kegg-bin\/show_pathway\?map=hsa04110&multi_query=/, { timeout: 60_000, waitUntil: 'commit' })
  const query = decodeURIComponent(new URL(kegg.url()).searchParams.get('multi_query') ?? '')
  expect(query).toMatch(/^hsa:\d+ #ff0000,black/m)          // genes found by both runs
  await kegg.close()

  await row.click()
  const sel = page.getByRole('complementary', { name: 'Selected terms' })
  await expect(sel.getByRole('link', { name: /KEGG map with the genes of the 2 runs, coloured by run/ })).toBeVisible({ timeout: 60_000 })
  await expect(sel.getByRole('link', { name: /KEGG map: the \d+ genes of/ })).toHaveCount(2)
  await expect(sel).toContainText('KEGG colours: red = found by both runs')
  await page.screenshot({ path: process.env.FLAME_SHOT ?? 'test-results/compare-kegg.png', fullPage: false })
  expect(errors).toEqual([])
})
