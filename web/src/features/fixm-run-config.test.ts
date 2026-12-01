import { describe, expect, it } from 'vitest'
import type { AnalyteList } from '../api/types'
import { dropHiddenBackgrounds, perToolFor } from './NewRunPanel'
import { offersAny } from './UpDownRunPanel'

const list = (id: string, organismTaxId: number): AnalyteList =>
  ({ id, name: id, analyteType: 'gene', organismTaxId, organismName: '', idFormat: 'USERINPUT', size: 3, created: 0, meta: {} })

const human = list('human', 9606), mouse = list('mouse', 10090), humanBg = list('humanBg', 9606)
const lists = [human, mouse, humanBg]

describe('custom background per list (M95)', () => {
  it('sends a background only with lists of its own organism', () => {
    const perTool = { gprofiler: { backgroundListId: 'humanBg' } }
    expect(perToolFor(perTool, human, lists, ['human', 'mouse'], 0.05).gprofiler).toEqual({ backgroundListId: 'humanBg', threshold: 0.05 })
    expect(perToolFor(perTool, mouse, lists, ['human', 'mouse'], 0.05).gprofiler.backgroundListId).toBeUndefined()
  })
  it('never uses one of the analysed lists, or a deleted list, as background', () => {
    expect(perToolFor({ gprofiler: { backgroundListId: 'humanBg' } }, human, lists, ['human', 'humanBg'], 0.05).gprofiler.backgroundListId).toBeUndefined()
    expect(perToolFor({ gprofiler: { backgroundListId: 'gone' } }, human, lists, ['human'], 0.05).gprofiler.backgroundListId).toBeUndefined()
  })
  it('keeps the tool threshold, or the shared one', () => {
    expect(perToolFor({ string: { threshold: 0.01 } }, human, lists, ['human'], 0.05).string.threshold).toBe(0.01)
  })
  it('clears a background that is no longer offered', () => {
    const p = { gprofiler: { backgroundListId: 'humanBg', correction: 'fdr' }, string: { threshold: 0.01 } }
    expect(dropHiddenBackgrounds(p, ['humanBg'])).toBe(p)   // unchanged: no re-render loop
    expect(dropHiddenBackgrounds(p, ['other'])).toEqual({ gprofiler: { backgroundListId: undefined, correction: 'fdr' }, string: { threshold: 0.01 } })
  })
})

describe('tools that offer none of the chosen sources (M41)', () => {
  const gprofiler = { datasources: ['GO:BP', 'GO:MF', 'KEGG', 'REAC'] }
  it('is false when the tool offers none of them', () => {
    expect(offersAny(gprofiler, ['PANGLAO', 'CELLMARKER'])).toBe(false)
    expect(offersAny(undefined, ['GO:BP'])).toBe(false)
  })
  it('is true when it offers at least one', () => {
    expect(offersAny(gprofiler, ['PANGLAO', 'KEGG'])).toBe(true)
  })
})
