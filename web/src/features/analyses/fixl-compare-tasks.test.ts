import { QueryClient, QueryClientProvider } from '@tanstack/react-query'
import { createElement } from 'react'
import { renderToStaticMarkup } from 'react-dom/server'
import { describe, expect, it, vi } from 'vitest'

// Plotly needs a browser: the Plot stub records what the views pass to it.
const plots = vi.hoisted(() => [] as Record<string, unknown>[])
vi.mock('../../components/charts', () => ({ Plot: (p: Record<string, unknown>) => { plots.push(p); return null }, NetworkGraph: () => null }))
vi.mock('react-router-dom', async (orig) => ({ ...(await orig<typeof import('react-router-dom')>()), useNavigate: () => () => {} }))
const { taskPollInterval } = await import('./tasks')
const { TaskResultModal } = await import('./Analyses')
const { ApiError } = await import('../../api/client')

const modal = (qc: QueryClient) => renderToStaticMarkup(createElement(QueryClientProvider, { client: qc }, createElement(TaskResultModal, { id: 't1', lists: [], onClose: () => {} })))

// L78: when GET /analyses/<id> failed, the modal showed "running" forever and polled every 1.2 s.
describe('analysis status errors (L78)', () => {
  it('stops polling when the analysis is gone (404)', () => {
    expect(taskPollInterval({ status: 'error', error: new ApiError(404, 'Analysis not found.') })).toBe(false)
    expect(taskPollInterval({ status: 'error', error: new ApiError(404, 'Analysis not found.'), data: { status: 'running' } })).toBe(false)
  })
  it('keeps polling through a short server or network error', () => {
    expect(taskPollInterval({ status: 'error', error: new ApiError(503, 'busy'), data: { status: 'running' } })).toBe(1200)
    expect(taskPollInterval({ status: 'error', error: new ApiError(0, 'unreachable') })).toBe(1200)
    expect(taskPollInterval({ status: 'error', error: new ApiError(502, 'busy'), data: { status: 'complete' } })).toBe(false)
  })
  it('still polls while the analysis runs or before the first answer', () => {
    expect(taskPollInterval({ status: 'pending' })).toBe(1200)
    expect(taskPollInterval({ status: 'success', data: { status: 'running' } })).toBe(1200)
    expect(taskPollInterval({ status: 'success', data: { status: 'complete' } })).toBe(false)
  })
  it('shows the error in the result window, not a progress bar', () => {
    // retryOnMount off: the failed request is not sent again during this server-side render.
    const qc = new QueryClient({ defaultOptions: { queries: { retryOnMount: false } } })
    const q = qc.getQueryCache().build(qc, { queryKey: ['task', null, 't1'] })
    q.setState({ status: 'error', error: new ApiError(404, 'Analysis not found.'), fetchStatus: 'idle' })
    const html = modal(qc)
    expect(html).toContain('Analysis not found.')
    expect(html).not.toContain('keeps running')
  })
})

// L79: the hover of a selected regulator bar read "mean rank #e11d48" (its marker colour).
describe('regulator bar hover (L79)', () => {
  it('reads the mean rank from the data, not the marker colour', () => {
    const qc = new QueryClient()
    const r = { kind: 'tf', tool: 'ChEA3', citation: '', queried: 10, libraries: [], note: '',
      regulators: [{ rank: 1, name: 'TP53', score: 3.5, libraries: [], overlap: ['A', 'B'] }, { rank: 2, name: 'MYC', score: 7.25, libraries: [], overlap: ['C'] }] }
    qc.setQueryData(['task', null, 't1'], { id: 't1', type: 'tf', status: 'complete', result: r })
    plots.length = 0
    modal(qc)
    const tr = (plots[plots.length - 1].data as Record<string, unknown>[])[0]
    expect(String(tr.hovertemplate)).not.toContain('marker.color')
    expect(tr.hovertext).toEqual(['TP53<br>2 genes of your list · mean rank 3.5', 'MYC<br>1 genes of your list · mean rank 7.25'])
  })
})
