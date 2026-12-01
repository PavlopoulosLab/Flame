import { createElement } from 'react'
import { renderToStaticMarkup } from 'react-dom/server'
import { MemoryRouter, Route, Routes } from 'react-router-dom'
import { describe, expect, it, vi } from 'vitest'
import infoSrc from './Info.tsx?raw'

// Flame built with FLAME_BASE_PATH=/flame/ and a server with FLAME_RETENTION_DAYS=7.
vi.mock('../api/client', async (orig) => ({ ...(await orig<typeof import('../api/client')>()), API_BASE: '/flame/api' }))
vi.mock('../api/hooks', () => ({ useConfig: () => ({ data: { limits: { retentionDays: 7 } } }) }))

const helpAt = async (topic: string) => {
  const { default: HelpPage } = await import('./Help')
  return renderToStaticMarkup(createElement(MemoryRouter, { initialEntries: [`/help/${topic}`] },
    createElement(Routes, null, createElement(Route, { path: '/help/:topic?', element: createElement(HelpPage) }))))
}

describe('L105: the survival example link follows the base path', () => {
  it('builds the href from API_BASE, like the other example files', async () => {
    const html = await helpAt('formats')
    expect(html).toContain('href="/flame/api/inputs/examples/survival/file"')
    expect(html).not.toMatch(/href="\/api\//)
  })
})

describe('L107: the Sessions help gives the server retention', () => {
  it('reads retentionDays from the config', async () => {
    const html = await helpAt('session')
    expect(html).toContain('A workspace is deleted after 7 days without use')
    expect(html).not.toContain('30 days')
  })
})

describe('L103: the Python quick start prints a workspace link the app can open', () => {
  it('replaces /api/v1 with /w/<ws>', () => {
    const base = /BASE = "([^"]+)"/.exec(infoSrc)![1]
    const [, from] = /BASE\.replace\("([^"]+)", f"\/w\/\{ws\}"\)/.exec(infoSrc)!
    const url = base.replace(from, '/w/0123abcd')
    // The SPA route is /w/:ws, with nothing after the id.
    expect(url).toBe('https://YOUR-FLAME-SERVER/w/0123abcd')
  })
})
