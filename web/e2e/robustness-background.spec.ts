import { expect, test } from '@playwright/test'

/**
 * The robustness check takes the background of the enrichment it checks. Needs the MSigDB gene sets and, for the
 * enrichment run, clusterProfiler: set FLAME_ONLINE=1 to run it. FLAME_BG_SHOTS, if set, is a folder for screenshots.
 */
test('a robustness check inherits the background of the enrichment run', async ({ page, request }) => {
  test.skip(!process.env.FLAME_ONLINE, 'needs FLAME_ONLINE=1')
  test.setTimeout(300_000)
  page.setDefaultTimeout(20_000)
  const shots = process.env.FLAME_BG_SHOTS
  const ws = (await (await request.post('/api/v1/workspace', { data: {} })).json()).id as string
  const headers = { 'X-Flame-Workspace': ws }
  const post = async (path: string, data: unknown) => (await request.post(`/api/v1${path}`, { headers, data })).json()
  const get = async (path: string) => (await request.get(`/api/v1${path}`, { headers })).json()
  const bgText = (await get('/inputs/examples/background')).text as string
  const bg = await post('/lists', { name: 'My measured genes', text: bgText, organismTaxId: 9606, meta: { role: 'background' } })
  const list = await post('/lists', { name: 'My genes', text: (await get('/inputs/examples/upload')).text, organismTaxId: 9606 })
  await post('/runs', { listId: list.id, tools: ['clusterprofiler'], datasources: ['REAC'], perTool: { clusterprofiler: { backgroundListId: bg.id } } })
  await expect.poll(async () => (await get('/runs'))[0].status, { timeout: 200_000 }).toBe('complete')

  await page.goto(`/w/${ws}?tab=input`)
  await page.getByRole('button', { name: /Robustness check/ }).first().click()
  const dlg = page.getByRole('dialog', { name: 'Robustness check' })
  await dlg.getByRole('combobox', { name: /^List/ }).selectOption(list.id)
  const sel = dlg.getByRole('combobox', { name: /Background/ })
  await expect(sel.locator('option:checked')).toContainText(/Same as clusterProfiler.*My measured genes/)
  await sel.selectOption('genome')
  await expect(dlg).toContainText('will not describe the robustness of that run')
  await sel.selectOption('')
  if (shots) await dlg.screenshot({ path: `${shots}/robustness-start.png` })
  await dlg.getByRole('button', { name: 'Run MSigDB' }).click()
  const result = page.getByRole('dialog').filter({ hasText: 'Stability of each term' })
  await expect(result).toBeVisible({ timeout: 150_000 })
  await expect(result).toContainText(/My measured genes · [\d,]+ genes \(as in clusterProfiler/)
  if (shots) await result.screenshot({ path: `${shots}/robustness-result.png` })
  const st = await get(`/analyses/${(await get('/analyses'))[0].id}`)
  expect(st.result.backgroundMode).toBe('custom')
  expect(st.result.universe).toBeLessThanOrEqual(bg.size)
})
