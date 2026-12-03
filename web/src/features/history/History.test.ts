import { describe, expect, it } from 'vitest'
import type { Run } from '../../api/types'
import type { TaskSummary } from '../analyses/tasks'
import { historyItems, whenText } from './History'

const run = (o: Partial<Run>) => ({ id: 'gprofiler_1', tool: 'g:Profiler', title: 'g:Profiler (1)', paradigm: 'ORA', listName: 'Up', status: 'complete', resultCount: 42, created: 100, ...o }) as Run
const task = (o: Partial<TaskSummary>) => ({ id: 't1', type: 'kinase', label: 'Kinases of Up', status: 'complete', started: 200, ...o }) as TaskSummary

describe('historyItems', () => {
  it('lists runs, analyses and variant annotations together, newest first', () => {
    const h = historyItems([run({}), run({ id: 'string_2', title: 'STRING (2)', created: 300, status: 'running' })],
      [task({}), task({ id: 't2', type: 'tf', label: 'Transcription factors of Up', started: 150 })],
      [{ id: 'v1', name: 'GWAS', status: 'complete', inputCount: 120, created: 250 }])
    expect(h.map((x) => x.key)).toEqual(['run:string_2', 'variants:v1', 'analysis:t1', 'analysis:t2', 'run:gprofiler_1'])
    expect(h[0].status).toBe('running')
    expect(h[4].detail).toBe('Enrichment · Up · 42 terms')
    expect(h[2].detail).toBe('Kinases · KEA3')
    expect(h[1].detail).toBe('Variant annotation · 120 variants')
  })
  it('names X2K kinase analyses and GSEA runs', () => {
    expect(historyItems([run({ paradigm: 'GSEA', resultCount: null })], [task({ meta: { method: 'x2k' } })], [])
      .map((x) => x.detail)).toEqual(['Kinases · X2K', 'GSEA · Up'])
  })
  it('is empty for a new workspace', () => { expect(historyItems([], [], [])).toEqual([]) })
  it('lists a metabolite analysis that became a run once, as that run', () => {
    const h = historyItems([run({ id: 'metabolites_3', tool: 'KEGG compounds', title: 'Prostate', created: 400 })],
      [task({ id: 'm1', type: 'metabolites', label: 'Metabolite pathways of X', started: 390, runId: 'metabolites_3' }),
        task({ id: 'm2', type: 'metabolites', label: 'Metabolite pathways of Y', status: 'running', started: 410 })], [])
    expect(h.map((x) => x.key)).toEqual(['analysis:m2', 'run:metabolites_3'])
    expect(h[1].title).toBe('Prostate')
  })
})

describe('whenText', () => {
  it('says how long ago, then the date', () => {
    const now = 1_800_000_000
    expect(whenText(now - 10, now)).toBe('just now')
    expect(whenText(now - 300, now)).toBe('5 min ago')
    expect(whenText(now - 7200, now)).toBe('2 h ago')
    expect(whenText(now - 3 * 86400, now)).toMatch(/^\d{1,2} [A-Z][a-z]{2}/)
  })
})
