import { expect, test } from '@playwright/test'

/**
 * New run → Background: upload the genes an experiment measured (a table, IDs in its first column, with a header),
 * use it for every tool that takes a background, and check the run used it. The g:Profiler run needs the internet:
 * set FLAME_ONLINE=1. FLAME_BG_OUT, if set, is a file path for a screenshot of the panel.
 */
test('upload a background list before choosing the tools', async ({ page, request }) => {
  test.setTimeout(240_000)
  const errors: string[] = []
  page.on('pageerror', (e) => errors.push(e.message))
  const ws = (await (await request.post('/api/v1/workspace')).json()).id as string
  const headers = { 'X-Flame-Workspace': ws }
  const ranked = (await (await request.get('/api/v1/inputs/examples/ranked', { headers })).json()).text as string
  const rows = ranked.split(/\r?\n/).slice(1).filter(Boolean).map((l) => l.split(/[\t,]/))
  rows.sort((a, b) => Number(b[1]) - Number(a[1]))
  await request.post('/api/v1/lists', { headers, data: { name: 'Top 200', ids: rows.slice(0, 200).map((r) => r[0]), organismTaxId: 9606 } })

  await page.goto(`/w/${ws}`)
  await page.getByRole('button', { name: /New run/ }).first().click()
  const panel = page.getByRole('dialog', { name: 'New enrichment run' })
  await expect(panel.getByRole('combobox', { name: 'Background for all tools' })).toHaveValue('')
  await panel.getByRole('button', { name: 'Upload a background list…' }).click()

  const up = page.getByRole('dialog', { name: 'Upload a background list' })
  await expect(up).toContainText('Homo sapiens')
  await up.getByLabel('A file').setInputFiles({ name: 'measured genes.csv', mimeType: 'text/csv',
    buffer: Buffer.from('gene,baseMean,padj\n' + rows.map((r) => `${r[0]},100,0.5`).join('\n')) })
  await expect(up.getByLabel('Only the first column')).toBeChecked()
  await expect(up.getByLabel('Skip the first row (header)')).toBeChecked()
  await expect(up.getByRole('button', { name: `Use as background (${rows.length.toLocaleString()} IDs)` })).toBeEnabled()
  await up.getByRole('button', { name: /Use as background/ }).click()
  await expect(up).toBeHidden()

  // Chosen for all tools; the uploaded list is not offered as a list to analyse.
  const bgSelect = panel.getByRole('combobox', { name: 'Background for all tools' })
  await expect(bgSelect.locator('option:checked')).toHaveText(/measured genes .*background/)
  await expect(panel.locator('.run-lists')).not.toContainText('measured genes')
  // Tools that cannot use a background cannot be picked while one is chosen; "Select all" leaves them out.
  await expect(panel).toContainText('Enrichr and Reactome cannot use your own background')
  await expect(panel.getByRole('button', { name: /Enrichr/ })).toBeDisabled()
  await expect(panel.getByRole('button', { name: /Reactome/ })).toBeDisabled()
  await panel.getByRole('button', { name: 'Select all' }).first().click()
  await expect(panel.getByRole('button', { name: /Enrichr/ })).toHaveAttribute('aria-pressed', 'false')
  await expect(panel.getByRole('button', { name: /STRING/ })).toHaveAttribute('aria-pressed', 'true')
  await bgSelect.scrollIntoViewIfNeeded()
  if (process.env.FLAME_BG_OUT) await page.screenshot({ path: process.env.FLAME_BG_OUT })
  const bgId = await bgSelect.inputValue()
  await bgSelect.selectOption('')
  await expect(panel.getByRole('button', { name: /Enrichr/ })).toBeEnabled()
  await bgSelect.selectOption(bgId)
  await panel.getByRole('button', { name: 'Clear' }).first().click()
  await panel.getByRole('button', { name: /g:Profiler/ }).click()
  await panel.getByRole('button', { name: /per-tool settings/ }).click()
  await expect(panel.locator('.tool-settings select').last()).toContainText('Same as for all tools (measured genes)')
  expect(errors).toEqual([])

  if (!process.env.FLAME_ONLINE) return
  await panel.getByRole('button', { name: 'Run enrichment' }).click()
  await expect(panel).toBeHidden({ timeout: 30_000 })
  let runId = ''
  await expect.poll(async () => {
    const runs = await (await request.get('/api/v1/runs', { headers })).json()
    runId = runs[0]?.id ?? ''
    return runs[0]?.status
  }, { timeout: 180_000 }).toBe('complete')
  const details = await (await request.get(`/api/v1/runs/${runId}/details`, { headers })).json()
  expect(details.backgroundList).toBe('measured genes')
  expect(details.backgroundSize).toBeGreaterThan(10000)
})

/** The upload window: start from a list of the workspace (used as it is, not copied), or load the example. */
test('background from one of your lists, or the example', async ({ page, request }) => {
  const errors: string[] = []
  page.on('pageerror', (e) => errors.push(e.message))
  const ws = (await (await request.post('/api/v1/workspace')).json()).id as string
  const headers = { 'X-Flame-Workspace': ws }
  const genes = (await (await request.get('/api/v1/inputs/examples/upload', { headers })).json()).text.split(/\s+/).filter(Boolean) as string[]
  await request.post('/api/v1/lists', { headers, data: { name: 'My genes', ids: genes, organismTaxId: 9606 } })
  const measured = await (await request.post('/api/v1/lists', { headers, data: { name: 'Measured', ids: [...genes, ...Array.from({ length: 300 }, (_, i) => `GENE${i}`)], organismTaxId: 9606 } })).json()

  await page.goto(`/w/${ws}`)
  await page.getByRole('button', { name: /New run/ }).first().click()
  const panel = page.getByRole('dialog', { name: 'New enrichment run' })
  await panel.locator('.run-lists label', { hasText: 'Measured' }).locator('input').uncheck().catch(() => {})
  await panel.locator('.run-lists label', { hasText: 'My genes' }).locator('input').check()
  // The main menu offers the workspace's lists from the start; the analysed one is greyed out.
  const bgSelect = panel.getByRole('combobox', { name: 'Background for all tools' })
  await expect(bgSelect.locator('option', { hasText: 'My genes' })).toBeDisabled()
  await panel.getByRole('button', { name: 'Upload a background list…' }).click()
  const up = page.getByRole('dialog', { name: 'Upload a background list' })
  const from = up.getByRole('combobox', { name: 'Start from one of your lists' })
  await expect(from.locator('option', { hasText: 'My genes' })).toBeDisabled()
  await from.selectOption(measured.id)
  await expect(up.getByRole('button', { name: `Use as background (${genes.length + 300} IDs)` })).toBeEnabled()
  await up.getByRole('button', { name: /Use as background/ }).click()
  await expect(bgSelect).toHaveValue(measured.id)
  expect((await (await request.get('/api/v1/lists', { headers })).json()).length).toBe(2)   // no copy

  await panel.getByRole('button', { name: 'Upload a background list…' }).click()
  await up.getByRole('button', { name: 'Load example' }).click()
  await expect(up.getByRole('textbox', { name: 'Name' })).toHaveValue('Example background (liver tumour vs normal)')
  if (process.env.FLAME_BG_MODAL_OUT) await page.screenshot({ path: process.env.FLAME_BG_MODAL_OUT })
  await expect(up.getByRole('button', { name: /Use as background \(\d{2},\d{3} IDs\)/ })).toBeEnabled()
  await up.getByRole('button', { name: /Use as background/ }).click()
  await expect(bgSelect.locator('option:checked')).toHaveText(/Example background .*background/)
  const lists = await (await request.get('/api/v1/lists', { headers })).json() as { name: string; id: string }[]
  const ex = await (await request.get(`/api/v1/lists/${lists.find((l) => l.name.startsWith('Example background'))!.id}`, { headers })).json()
  const exIds = new Set((ex.ids as string[]).map((g) => g.toUpperCase()))
  expect(genes.every((g) => exIds.has(g.toUpperCase()))).toBe(true)   // the example list's genes are all in it
  expect(errors).toEqual([])
})
