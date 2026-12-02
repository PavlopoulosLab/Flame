import { describe, expect, it } from 'vitest'
import { activeJobsDelay, pollDelay } from './poll'

describe('pollDelay', () => {
  it('checks young jobs often and old ones rarely', () => {
    expect([0, 14, 15, 59, 60, 299, 300, 3600].map(pollDelay)).toEqual([1200, 1200, 2500, 2500, 5000, 5000, 10000, 10000])
  })
})

describe('activeJobsDelay', () => {
  it('stops when nothing is queued or running', () => {
    expect(activeJobsDelay('w1', [])).toBe(false)
    expect(activeJobsDelay('w1', [{ id: 'a', status: 'complete' }, { id: 'b', status: 'error' }])).toBe(false)
  })
  it('slows down as a run gets older, and speeds up again when a new run starts', () => {
    const t0 = 1_000_000
    expect(activeJobsDelay('w2', [{ id: 'gsea_1', status: 'running' }], t0)).toBe(1200)
    expect(activeJobsDelay('w2', [{ id: 'gsea_1', status: 'running' }], t0 + 30_000)).toBe(2500)
    expect(activeJobsDelay('w2', [{ id: 'gsea_1', status: 'running' }], t0 + 120_000)).toBe(5000)
    expect(activeJobsDelay('w2', [{ id: 'gsea_1', status: 'running' }], t0 + 600_000)).toBe(10000)
    // a run started now: the youngest decides
    expect(activeJobsDelay('w2', [{ id: 'gsea_1', status: 'running' }, { id: 'gprofiler_2', status: 'queued' }], t0 + 601_000)).toBe(1200)
  })
  it('keeps workspaces apart and forgets finished jobs', () => {
    const t0 = 2_000_000
    activeJobsDelay('w3', [{ id: 'gprofiler_1', status: 'running' }], t0)
    expect(activeJobsDelay('w4', [{ id: 'gprofiler_1', status: 'running' }], t0 + 400_000)).toBe(1200)   // same id, other workspace
    activeJobsDelay('w3', [{ id: 'gprofiler_1', status: 'complete' }], t0 + 400_000)                         // finished: forgotten
    expect(activeJobsDelay('w3', [{ id: 'gprofiler_1', status: 'running' }], t0 + 500_000)).toBe(1200)   // a rerun counts as new
  })
})
