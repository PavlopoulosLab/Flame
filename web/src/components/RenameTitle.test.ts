import { describe, expect, it, vi } from 'vitest'
import { renameTarget } from './RenameTitle'
import { historyItems } from '../features/history/History'
import type { Run } from '../api/types'
import type { TaskSummary } from '../features/analyses/tasks'

vi.mock('./charts', () => ({ Plot: () => null }))   // Top Terms imports Plotly, which needs a browser

describe('renameTarget', () => {
  it('trims and drops control characters', () => {
    expect(renameTarget('  GO,\tstrict \u0001 ', 'g:Profiler (3)')).toBe('GO,strict')
  })
  it('an empty field, or the automatic title typed back, goes back to the automatic title', () => {
    expect(renameTarget('   ', 'g:Profiler (3)')).toBe('')
    expect(renameTarget('g:Profiler (3)', 'g:Profiler (3)')).toBe('')
  })
  it('a variant annotation (no automatic title) cannot be left without a name', () => {
    expect(renameTarget('  ')).toBeNull()
    expect(renameTarget('Asthma hits')).toBe('Asthma hits')
  })
  it('cuts to 80 characters, as the server allows', () => {
    expect(renameTarget('x'.repeat(100), 'auto')).toHaveLength(80)
  })
})

describe('historyItems carry the titles to rename', () => {
  it('shows the own title and keeps the automatic one', () => {
    const run = { id: 'r1', tool: 'g:Profiler', title: 'Strict GO', autoTitle: 'g:Profiler (1)', name: 'Strict GO', status: 'complete',
      created: 2, paradigm: 'ORA', listName: 'DE', resultCount: 5 } as unknown as Run
    const task = { id: 't1', type: 'kinase', label: 'Kinases of DE', autoLabel: 'Kinases of DE', name: null, status: 'complete', started: 1 } as TaskSummary
    const [a, b] = historyItems([run], [task], [{ id: 'v1', name: 'Variants', status: 'complete', inputCount: 3, created: 0 }])
    expect(a).toMatchObject({ kind: 'run', title: 'Strict GO', name: 'Strict GO', autoTitle: 'g:Profiler (1)' })
    expect(b).toMatchObject({ kind: 'analysis', title: 'Kinases of DE', name: null, autoTitle: 'Kinases of DE' })
    expect(historyItems([], [], [{ id: 'v1', name: 'Variants', status: 'complete', inputCount: 3, created: 0 }])[0])
      .toMatchObject({ kind: 'variants', name: 'Variants' })
  })
})

describe('Top Terms column labels', () => {
  it('use a run\'s own title, else the tool name (with the number only when a tool repeats)', async () => {
    const { runLabeller } = await import('../features/compare/TopTerms')
    const runs = [
      { id: 'a', tool: 'g:Profiler', displayNumber: 1, label: 'Strict GO', custom: true },
      { id: 'b', tool: 'Enrichr', displayNumber: 1, label: 'Enrichr (1)' },
      { id: 'c', tool: 'STRING', displayNumber: 1, label: 'STRING (1)' },
      { id: 'd', tool: 'STRING', displayNumber: 2, label: 'STRING (2)' },
    ] as never[]
    const label = runLabeller(runs)
    expect(runs.map(label)).toEqual(['Strict GO', 'Enrichr', 'STRING (1)', 'STRING (2)'])
  })
})
