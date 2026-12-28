import { expect, test } from '@playwright/test'

/**
 * Lists saved from a volcano plot are tested against the genes of the volcano table without the user choosing it.
 * The g:Profiler run needs the internet: set FLAME_ONLINE=1. FLAME_BG_SHOTS, if set, is a folder for screenshots.
 */
test('the measured genes of a volcano table are the default background', async ({ page, request }) => {
  test.setTimeout(240_000)
  const errors: string[] = []
  page.on('pageerror', (e) => errors.push(e.message))
  const shots = process.env.FLAME_BG_SHOTS
  await page.goto('/start?new=1&example=volcano')
  await page.waitForURL(/\/w\/[0-9a-f]{32}/)
  const ws = page.url().match(/\/w\/([0-9a-f]{32})/)![1]
  const headers = { 'X-Flame-Workspace': ws }
  const lists = async () => (await (await request.get('/api/v1/lists', { headers })).json()) as { id: string; name: string; size: number; meta: Record<string, string> }[]
  const dlg = page.getByRole('dialog')
  await dlg.getByRole('button', { name: 'Draw plot' }).click({ timeout: 30_000 })
  await dlg.getByRole('button', { name: /Save and continue to GO enrichment/ }).click({ timeout: 60_000 })

  // Up & down panel: the background is on, and tools that cannot use one are left out.
  const go = page.getByRole('dialog', { name: /GO enrichment of up- and down-regulated genes/ })
  await expect(go.getByLabel(/Compare with the .* measured genes of the experiment/)).toBeChecked({ timeout: 60_000 })
  await expect(go.getByRole('button', { name: /Enrichr/ })).toBeDisabled()
  if (shots) await page.screenshot({ path: `${shots}/updown.png` })
  const all = await lists()
  const bg = all.filter((l) => l.meta.role === 'background')
  expect(bg).toHaveLength(1)
  expect(bg[0].size).toBeGreaterThan(10_000)
  for (const d of ['up', 'down']) expect(all.find((l) => l.meta.direction === d)?.meta.backgroundListId).toBe(bg[0].id)
  await page.keyboard.press('Escape')

  // New run on the up list: chosen by default; the whole genome can still be chosen, with a warning.
  await page.goto(`/w/${ws}`)
  await page.getByRole('button', { name: /New run/ }).first().click()
  const panel = page.getByRole('dialog', { name: 'New enrichment run' })
  const sel = panel.getByRole('combobox', { name: 'Background for all tools' })
  const tick = (name: string) => panel.locator('.run-lists label', { hasText: name }).getByRole('checkbox')
  await panel.getByRole('button', { name: 'None', exact: true }).first().click()
  await tick('Volcano up').check()                       // its partner is ticked with it
  await expect(tick('Volcano down')).toBeChecked()
  await expect(sel).toHaveValue('measured')
  await expect(panel.getByRole('button', { name: /Enrichr/ })).toBeDisabled()
  if (shots) await panel.screenshot({ path: `${shots}/newrun.png` })
  await sel.selectOption('')
  await expect(panel).toContainText('will be compared with the whole genome')
  if (shots) await panel.screenshot({ path: `${shots}/warning.png` })
  await sel.selectOption('measured')
  if (process.env.FLAME_ONLINE) {
    await panel.getByRole('button', { name: /^(Start|Run)/ }).last().click()
    await expect.poll(async () => ((await (await request.get('/api/v1/runs', { headers })).json()) as { status: string }[]).filter((r) => r.status === 'complete').length, { timeout: 150_000 }).toBeGreaterThan(0)
    const run = ((await (await request.get('/api/v1/runs', { headers })).json()) as { status: string; params: Record<string, string> }[])[0]
    expect(run.params.backgroundMode).toBe('custom')
    expect(run.params.metric).toBe('fdr')
  }
  expect(errors).toEqual([])
})
