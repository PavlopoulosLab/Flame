import { QueryClient, QueryClientProvider } from '@tanstack/react-query'
import { createElement } from 'react'
import { renderToStaticMarkup } from 'react-dom/server'
import { describe, expect, it, vi } from 'vitest'

// Review 2026-12-03 (networks). Plotly needs a browser: the Plot stub records what the views pass to it.
const plots = vi.hoisted(() => [] as Record<string, unknown>[])
vi.mock('../../components/charts', () => ({ Plot: (p: Record<string, unknown>) => { plots.push(p); return null }, NetworkGraph: () => null }))
vi.mock('react-router-dom', async (orig) => ({ ...(await orig<typeof import('react-router-dom')>()), useNavigate: () => () => {} }))
const { negLog10P } = await import('./tasks')
const { TaskResultModal } = await import('./Analyses')

const modal = (qc: QueryClient) => renderToStaticMarkup(createElement(QueryClientProvider, { client: qc }, createElement(TaskResultModal, { id: 't1', lists: [], onClose: () => {} })))
const withTask = (st: Record<string, unknown>) => { const qc = new QueryClient(); qc.setQueryData(['task', null, 't1'], { id: 't1', type: 'kinase', ...st }); return qc }

describe('result window subtitle names the tool of the analysis', () => {
  it('says X2K while an X2K analysis runs or after it failed, not KEA3', () => {
    for (const st of [{ status: 'running', result: null }, { status: 'error', error: 'X2K did not respond (HTTP 503).' }]) {
      const html = modal(withTask({ ...st, meta: { method: 'x2k' } }))
      expect(html).toContain('X2K · ')
      expect(html).not.toContain('KEA3 · ')
    }
  })
  it('says KEA3 for a KEA3 analysis', () => {
    expect(modal(withTask({ status: 'running', meta: {} }))).toContain('KEA3 · ')
  })
})

const x2k = (extra: Record<string, unknown> = {}) => ({
  kind: 'kinase', method: 'x2k', tool: 'X2K', citation: '', queried: 3, libraries: [], note: 'X2K note.', scoreLabel: 'P-value',
  regulators: [{ rank: 1, name: 'CDK4', score: 1e-8, libraries: [], overlap: ['RB1'] }, { rank: 2, name: 'NOP', score: null, libraries: [], overlap: [] }],
  ...extra,
})

describe('X2K result', () => {
  it('draws a kinase without a P-value as 0, not as the longest bar', () => {
    expect(negLog10P(null)).toBe(0); expect(negLog10P(undefined)).toBe(0); expect(negLog10P(Number.NaN)).toBe(0)
    expect(negLog10P(0)).toBe(300); expect(negLog10P(0.01)).toBeCloseTo(2, 9)
    plots.length = 0
    modal(withTask({ status: 'complete', meta: { method: 'x2k' }, result: x2k() }))
    const tr = (plots[plots.length - 1].data as Record<string, unknown>[])[0]
    expect(tr.x).toEqual([8, 0])
  })
  it('says how many genes were sent out of the list and offers the left-out entries', () => {
    const html = modal(withTask({ status: 'complete', meta: { method: 'x2k' }, result: x2k({ queried: 3000, total: 4501, dropped: Array.from({ length: 1501 }, (_, i) => `G${i}`) }) }))
    expect(html).toContain('3,000 genes queried of 4,501 entries in the list.')
    expect(html).toContain('Copy the 1,501 left out')
    const plain = modal(withTask({ status: 'complete', meta: { method: 'x2k' }, result: x2k({ total: 3, dropped: [] }) }))
    expect(plain).toContain('3 genes queried.')
    expect(plain).not.toContain('left out')
  })
})
