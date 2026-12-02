import { describe, expect, it, vi } from 'vitest'
import type { WorkspaceSummary } from '../api/types'
import { isEmptyWorkspace, reusableWorkspace } from './startWorkspace'

const ID = 'a'.repeat(32)
const isId = (x: string | null | undefined) => typeof x === 'string' && /^[0-9a-f]{32}$/.test(x)
const summary = (over: Partial<WorkspaceSummary> = {}) =>
  ({ id: ID, created: 0, expires: 0, hasEmail: false, lists: [], runs: [], sources: [], ...over }) as WorkspaceSummary

describe('reusableWorkspace', () => {
  it('reuses the session workspace while it is empty', async () => {
    const load = vi.fn().mockResolvedValue(summary())
    expect(await reusableWorkspace(ID, load, isId)).toBe(ID)
    expect(load).toHaveBeenCalledWith(ID)
  })
  it('starts a new one when the session workspace holds lists, runs or gene sets', async () => {
    for (const over of [{ lists: [{}] }, { runs: [{}] }, { sources: [{}] }] as Partial<WorkspaceSummary>[])
      expect(await reusableWorkspace(ID, vi.fn().mockResolvedValue(summary(over)), isId)).toBeNull()
  })
  it('starts a new one when there is no session workspace, or it is gone', async () => {
    const load = vi.fn()
    expect(await reusableWorkspace(null, load, isId)).toBeNull()
    expect(await reusableWorkspace('not-an-id', load, isId)).toBeNull()
    expect(load).not.toHaveBeenCalled()
    expect(await reusableWorkspace(ID, vi.fn().mockRejectedValue(new Error('Workspace not found')), isId)).toBeNull()
  })
  it('isEmptyWorkspace', () => {
    expect(isEmptyWorkspace(summary())).toBe(true)
    expect(isEmptyWorkspace(summary({ lists: [{} as never] }))).toBe(false)
  })
})
