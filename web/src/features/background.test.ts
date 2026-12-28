import { describe, expect, it, vi } from 'vitest'
import type { AnalyteList } from '../api/types'
import { genomeWarning, linkedBackground, MEASURED, mixedBackgrounds } from './background'

vi.mock('../components/charts', () => ({ Plot: () => null }))
vi.mock('../api/client', () => ({ api: () => Promise.resolve(null), getWorkspaceId: () => 'ws1', saveText: () => undefined, API_BASE: '' }))
const { perToolFor, GENOME } = await import('./NewRunPanel')

const list = (id: string, meta = {}, organismTaxId = 9606) => ({ id, name: id, organismTaxId, size: 200, meta } as unknown as AnalyteList)
const bg = list('bg', { role: 'background', source: 'measured' }), up = list('up', { method: 'volcano', backgroundListId: 'bg' }), pasted = list('pasted', { method: 'upload' })
const lists = [bg, up, pasted]

describe('measured genes as the background', () => {
  it('finds the background linked to a list', () => {
    expect(linkedBackground(up, lists)?.id).toBe('bg')
    expect(linkedBackground(pasted, lists)).toBeUndefined()
    expect(linkedBackground(up, [up])).toBeUndefined()                                  // deleted
    expect(linkedBackground(up, [{ ...bg, organismTaxId: 10090 }])).toBeUndefined()
  })
  it('sends each list its own background, and a tool\'s own choice wins', () => {
    const run = (l: AnalyteList, per = {}) => perToolFor(per, l, lists, ['up', 'pasted'], 0.05, ['gprofiler'], MEASURED).gprofiler.backgroundListId
    expect(run(up)).toBe('bg')
    expect(run(pasted)).toBeUndefined()
    expect(run(up, { gprofiler: { backgroundListId: GENOME } })).toBeUndefined()
  })
  it('keeps a ranked list as the background of the lists split from it, also when it is analysed too', () => {
    const ranked = list('ranked'), half = list('half', { backgroundListId: 'ranked' })
    expect(perToolFor({}, half, [ranked, half], ['ranked', 'half'], 0.05, ['string'], MEASURED).string.backgroundListId).toBe('ranked')
    expect(perToolFor({}, ranked, [ranked, half], ['ranked', 'half'], 0.05, ['string'], MEASURED).string.backgroundListId).toBeUndefined()
  })
  it('warns only for lists that may come from an experiment', () => {
    expect(genomeWarning(pasted)).toBe('')
    expect(genomeWarning(list('x', { method: 'volcano', backgroundNote: 'The table has only 300 genes, so it may be a filtered one.' }))).toMatch(/300 genes/)
    expect(genomeWarning(list('x', { method: 'fetch-disease' }))).toBeNull()
    expect(genomeWarning(list('x', { method: 'mirna' }))).toBeNull()
  })
  it('notices runs of one list with different backgrounds', () => {
    const r = (label: string, background: string, listName = 'L', paradigm = 'ORA') => ({ label, background, listName, paradigm })
    expect(mixedBackgrounds([r('a', 'genome'), r('b', 'M')])).toEqual({ genome: ['a'], own: ['b'] })
    expect(mixedBackgrounds([r('a', 'M'), r('b', 'M')])).toBeNull()
    expect(mixedBackgrounds([r('a', 'genome'), r('b', 'M', 'other')])).toBeNull()
    expect(mixedBackgrounds([r('a', 'genome', 'L', 'GSEA'), r('b', 'M')])).toBeNull()
  })
})
