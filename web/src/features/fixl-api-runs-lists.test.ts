// Review item L92: splitting a ranked list into up and down lists leaves no orphan 'up' list.
import { describe, expect, it } from 'vitest'
import { saveSplitPair, splitNoRoom } from './UpDownRunPanel'

describe('L92: up/down split saves both lists or none', () => {
  it('deletes the up list again when the down list fails, and rethrows', async () => {
    const made: string[] = []; const removed: string[] = []
    const mk = async (dir: 'up' | 'down') => {
      if (dir === 'down') throw new Error('You can keep at most 10 lists.')
      made.push(dir); return { id: `id-${dir}` }
    }
    await expect(saveSplitPair(mk, async (id) => { removed.push(id) })).rejects.toThrow('at most 10 lists')
    expect(made).toEqual(['up'])
    expect(removed).toEqual(['id-up'])
  })

  it('keeps both lists when both saves work', async () => {
    const removed: string[] = []
    const order: string[] = []
    await saveSplitPair(async (dir) => { order.push(dir); return { id: dir } }, async (id) => { removed.push(id) })
    expect(order).toEqual(['up', 'down'])
    expect(removed).toEqual([])
  })

  it('still reports the save error when deleting the up list also fails', async () => {
    const mk = async (dir: 'up' | 'down') => { if (dir === 'down') throw new Error('Name too long.'); return { id: 'u' } }
    await expect(saveSplitPair(mk, async () => { throw new Error('offline') })).rejects.toThrow('Name too long.')
  })

  it('blocks the split up front when two more lists do not fit', () => {
    expect(splitNoRoom(9, 10)).toMatch(/workspace has 9 of at most 10\. Delete 1 list first\./)
    expect(splitNoRoom(10, 10)).toMatch(/Delete 2 lists first/)
    expect(splitNoRoom(8, 10)).toBeNull()
    expect(splitNoRoom(50, 0)).toBeNull()   // 0: no limit
  })
})
