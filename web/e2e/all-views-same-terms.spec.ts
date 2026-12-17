import { readFileSync } from 'node:fs'
import { expect, test, type Page } from '@playwright/test'

/**
 * Every results view of one run shows the same top terms: the table and every plot follow one ranking ("by"), most
 * significant first by default, and each draws exactly the top 20 of that ranking. Checked by what the views draw
 * (Plotly data, table rows, SVG labels and titles, and the network's SVG export), for the default ranking and after
 * changing it once. The gene × gene views draw genes: they must be genes of those terms. Themes & word cloud
 * summarises all matching terms, so it is not part of the check. g:Profiler run: set FLAME_ONLINE=1.
 */
test.skip(!process.env.FLAME_ONLINE, 'set FLAME_ONLINE=1 to run')

const TERM_VIEWS = ['table', 'dotplot', 'barchart', 'lollipop', 'scatter', 'heatmap-tg', 'heatmap-tt', 'network-tg', 'network-tt',
  'sankey', 'chord', 'hive', 'circos']
const GENE_VIEWS = ['heatmap-gg', 'network-gg']

interface T { id: string; name: string; genes: string }

test('all views show the same top terms', async ({ page, request }) => {
  test.setTimeout(900_000)
  const ws = (await (await request.post('/api/v1/workspace')).json()).id as string
  const headers = { 'X-Flame-Workspace': ws }
  const text = (await (await request.get('/api/v1/inputs/examples/upload', { headers })).json()).text
  const l = await (await request.post('/api/v1/lists', { headers, data: { name: 'My genes', text, organismTaxId: 9606 } })).json()
  await request.post('/api/v1/runs', { headers, data: { listId: l.id, tools: ['gprofiler'], datasources: ['GO:BP', 'GO:CC', 'GO:MF', 'KEGG'] } })
  let runId = ''
  await expect.poll(async () => { const r = await (await request.get('/api/v1/runs', { headers })).json(); runId = r[0]?.id; return r[0]?.status }, { timeout: 200_000 }).toBe('complete')
  const all = (await (await request.post(`/api/v1/runs/${runId}/view`, { headers, data: { view: 'table', top: 'all' } })).json()).terms as T[]
  const byId = new Map(all.map((t) => [t.id, t]))
  const top20 = async (sortBy: string) =>
    ((await (await request.post(`/api/v1/runs/${runId}/view`, { headers, data: { view: 'table', top: 20, sortBy } })).json()).terms as T[]).map((t) => t.id).sort()

  const errors: string[] = []
  page.on('pageerror', (e) => errors.push(e.message))
  // Views are opened inside the page (as its tabs do), so the chosen ranking stays.
  const open = async (view: string) => {
    await page.evaluate((u) => { history.pushState({}, '', u); dispatchEvent(new PopStateEvent('popstate')) }, `/w/${ws}/runs/${runId}/${view}`)
    await expect(page.locator('.view-tab.active')).toBeVisible()
    await page.waitForLoadState('networkidle')
    await page.waitForTimeout(view.startsWith('network') ? 4000 : 1200)
  }

  /** Run terms named by labels; a shortened label ("…") counts for the shown terms it can be the start of. */
  const named = (labels: string[], shown: string[]) => {
    const out = new Set<string>()
    for (const x of labels.map((s) => s.trim()).filter(Boolean)) {
      const idsIn = [...byId.keys()].filter((id) => x.includes(`(${id})`))
      if (idsIn.length) { idsIn.forEach((i) => out.add(i)); continue }
      const fits = all.filter((t) => t.name === x || (x.endsWith('…') && t.name.startsWith(x.slice(0, -1)))).map((t) => t.id)
      const own = fits.filter((id) => shown.includes(id))
      ;(own.length ? own : fits).forEach((i) => out.add(i))
    }
    return out
  }
  const svgExportTexts = async () => {
    await page.locator('.export-image-btn:visible').first().click()
    const dlg = page.getByTestId('export-image')
    await dlg.locator('input[name="export-format"][value="svg"]').check()
    const [dl] = await Promise.all([page.waitForEvent('download'), page.getByRole('button', { name: 'Save image', exact: true }).click()])
    const svg = readFileSync((await dl.path())!, 'utf8')
    return [...svg.matchAll(/<text[^>]*>([\s\S]*?)<\/text>/g)].map((m) => m[1].replace(/<[^>]+>/g, '').replace(/&amp;/g, '&').replace(/&lt;/g, '<').replace(/&gt;/g, '>'))
  }
  /** The terms a view draws, or the genes for the gene × gene views. */
  const drawn = async (view: string, shown: string[]): Promise<string[]> => {
    if (view === 'table') {
      const rows = await page.locator('table tbody tr').allTextContents()
      return [...byId.keys()].filter((id) => rows.some((r) => r.includes(id)))
    }
    if (view.startsWith('network')) {
      const texts = await svgExportTexts()
      return view === 'network-gg' ? texts.map((t) => t.trim()).filter(Boolean) : [...named(texts, shown)]
    }
    if (['chord', 'hive', 'circos'].includes(view)) {
      const texts = [...await page.locator('.view-area svg text').allTextContents(), ...await page.locator('.view-area svg title').allTextContents()]
      // Chord titles name two terms ("a ↔ b: n genes") or one ("a: n genes, …").
      return [...named([...texts, ...texts.flatMap((t) => t.replace(/:\s[^:]*$/, '').split(' ↔ '))], shown)]
    }
    const ids = await page.locator('.js-plotly-plot').first().evaluate((el) => {
      const flat = (a: unknown): unknown[] => (Array.isArray(a) ? a.flatMap(flat) : [a])
      // Term ids: customdata of points (also of Sankey nodes and links); gene names: heatmap axes.
      const data = (el as unknown as { data: { customdata?: unknown; x?: unknown; node?: { customdata?: unknown }; link?: { customdata?: unknown } }[] }).data ?? []
      return [...new Set(data.flatMap((t) => [...flat(t.customdata), ...flat(t.node?.customdata), ...flat(t.link?.customdata), ...flat(t.x)]).filter((x): x is string => typeof x === 'string').flatMap((x) => x.split(',')))]
    })
    return view === 'heatmap-gg' ? ids : ids.filter((id) => byId.has(id))
  }

  await page.goto(`/w/${ws}/runs/${runId}/table`)
  const by = page.locator('.toolbar label', { hasText: /^by/ }).locator('select')
  for (const [ranking, choose] of [['-log10Pvalue', null], ['Gene Ratio', 'Gene Ratio']] as const) {
    if (choose) await by.selectOption(choose)
    const expected = await top20(ranking)
    expect(expected).toHaveLength(20)
    const genes = new Set(expected.flatMap((id) => byId.get(id)!.genes.split(/[,;\s]+/).filter(Boolean).map((g) => g.toUpperCase())))
    for (const view of [...TERM_VIEWS, ...GENE_VIEWS]) {
      await open(view)
      await expect(by, `${view}: ranking`).toHaveValue(ranking)
      const got = await drawn(view, expected)
      if (GENE_VIEWS.includes(view)) {
        expect(got.length, `${view}: genes drawn`).toBeGreaterThan(0)
        expect(got.filter((g) => !genes.has(g.replace(/^gene:/, '').toUpperCase())), `${view} (${ranking}): genes not in the top terms`).toEqual([])
      } else {
        expect([...got].sort(), `${view} (${ranking}): terms drawn`).toEqual(expected)
      }
    }
  }
  expect(errors).toEqual([])
})
