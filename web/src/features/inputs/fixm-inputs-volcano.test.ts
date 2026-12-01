import { describe, expect, it, vi } from 'vitest'

// The modal pulls in plotly, which needs a browser; the helpers under test do not.
vi.mock('plotly.js-dist-min', () => ({ default: {} }))
import { createAllOrNone, sampleGroups, upDownBlocker, upsetAutoPick, volcanoRankScore } from './InputModal'

const L = (id: string, organismTaxId = 9606) => ({ id, organismTaxId, idFormat: 'SYMBOL', analyteType: 'GENE' })

// M10: unticking a list must not re-tick the first two lists of the lists[0] group.
describe('upsetAutoPick', () => {
  const lists = [L('A'), L('B'), L('C', 10090), L('D', 10090)]
  it('pre-selects two compatible lists before the user touches the ticks', () => {
    expect(upsetAutoPick(lists, 0, false)).toEqual(['A', 'B'])
    expect(upsetAutoPick(lists, 2, false)).toBeNull()
  })
  it('leaves the selection alone once the user has ticked or unticked a list', () => {
    expect(upsetAutoPick(lists, 1, true)).toBeNull()
    expect(upsetAutoPick(lists, 0, true)).toBeNull()
  })
})

// M11: Log2, top-N or cluster changes reload the overview; the user's groups must survive.
describe('sampleGroups', () => {
  const samples = ['ctrl_1', 'ctrl_2', 'treat_1', 'treat_2', 'treat_3']
  it('guesses two groups from the name stems for a new table', () => {
    expect(sampleGroups({}, samples)).toEqual({ ctrl_1: 'B', ctrl_2: 'B', treat_1: 'A', treat_2: 'A', treat_3: 'A' })
  })
  it('keeps a manual assignment when the samples are the same', () => {
    const mine = { ctrl_1: 'B', ctrl_2: 'B', treat_1: 'A', treat_2: 'A', treat_3: '' } as const
    expect(sampleGroups({ ...mine }, samples)).toEqual(mine)
  })
  it('guesses again when the sample set changes', () => {
    const other = ['wt_1', 'wt_2', 'ko_1', 'ko_2']
    expect(sampleGroups({ ctrl_1: 'A', ctrl_2: 'B' }, other)).toEqual({ wt_1: 'B', wt_2: 'B', ko_1: 'A', ko_2: 'A' })
    expect(sampleGroups({ ctrl_1: 'A', ctrl_2: 'B', x: 'A' }, ['ctrl_1', 'ctrl_2'])).toEqual({ ctrl_1: '', ctrl_2: '' })
  })
})

// M12: check the limits before creating anything, and roll back on a failure.
describe('upDownBlocker', () => {
  const ok = { up: 40, down: 30, ranked: 5000, withRanked: true, listCount: 2, maxLists: 10, maxIds: 20000, maxRankedIds: 60000 }
  it('allows a save that fits', () => expect(upDownBlocker(ok)).toBeNull())
  it('blocks when the new lists would pass the workspace limit', () => {
    expect(upDownBlocker({ ...ok, listCount: 8 })).toMatch(/Delete 1 list first or untick the ranked list/)
    expect(upDownBlocker({ ...ok, listCount: 8, withRanked: false })).toBeNull()
    expect(upDownBlocker({ ...ok, listCount: 9, withRanked: false })).toMatch(/Delete 1 list first\./)
    expect(upDownBlocker({ ...ok, listCount: 50, maxLists: 0 })).toBeNull()   // 0: no limit
  })
  it('blocks a ranked list the server would refuse', () => {
    expect(upDownBlocker({ ...ok, ranked: 10 })).toMatch(/at least 15/)
    expect(upDownBlocker({ ...ok, ranked: 70000 })).toMatch(/at most 60,000/)
    expect(upDownBlocker({ ...ok, ranked: 10, withRanked: false })).toBeNull()
  })
  it('keeps the earlier checks', () => {
    expect(upDownBlocker({ ...ok, down: 0 })).toMatch(/Both directions/)
    expect(upDownBlocker({ ...ok, up: 30000 })).toMatch(/at most 20,000 IDs/)
  })
})

describe('createAllOrNone', () => {
  it('deletes the lists already created when a later one fails', async () => {
    const removed: string[] = []
    const steps = [async () => ({ id: 'up' }), async () => ({ id: 'down' }), async () => { throw new Error('You can keep at most 10 lists.') }]
    await expect(createAllOrNone(steps, async (id) => { removed.push(id) })).rejects.toThrow('at most 10 lists')
    expect(removed).toEqual(['up', 'down'])
  })
  it('returns every list in order when all succeed, and still rethrows if a delete fails', async () => {
    expect(await createAllOrNone([async () => ({ id: 'a' }), async () => ({ id: 'b' })], async () => undefined)).toEqual([{ id: 'a' }, { id: 'b' }])
    await expect(createAllOrNone([async () => ({ id: 'a' }), async () => { throw new Error('boom') }], async () => { throw new Error('gone') })).rejects.toThrow('boom')
  })
})

describe('M22: volcano ranked-list score', () => {
  it('uses the raw p when the server sends one, else the plotted p', () => {
    expect(volcanoRankScore({ logfc: -2, negLog10p: 1, rankNegLog10p: 3 })).toBe(-3)
    expect(volcanoRankScore({ logfc: 2, negLog10p: 1 })).toBe(1)
  })
})
