import { describe, expect, it } from 'vitest'
import { checkRestored, lostContents, SNAPSHOT_PATH, type SessionStatus } from './Session'

const status = (fingerprint: string | undefined, state: SessionStatus['state'], counts: Partial<SessionStatus['counts']> = {}): SessionStatus => ({
  created: 0, lastActive: 0, expires: 0, retentionDays: 30, lastSaved: null, state, storageBytes: 0, maxSessionBytes: 100, fingerprint,
  counts: { lists: 0, maxLists: 10, sources: 0, runsComplete: 0, runsActive: 0, runsFailed: 0, variantAnalyses: 0, variantActive: 0, analyses: 0, ...counts },
})

describe('undo snapshots are not saves (M104)', () => {
  it('asks the server for a snapshot, which does not mark the workspace as saved', () => {
    expect(SNAPSHOT_PATH).toBe('/workspace/export?snapshot=1')
  })
  it('tells a rolled-back load by the fingerprint, whatever the saved state says', () => {
    const snap = { format: 'flame-session', fingerprint: 'abc', contents: { lists: 2, sources: 0, runs: 3, variants: 0, analyses: 0 } }
    // Rolled back: same contents, though the workspace was never saved (the snapshot no longer marks it).
    expect(lostContents(snap, status('abc', 'unsaved', { lists: 2, runsComplete: 3 }))).toBe(false)
    // Committed with more than before: the counts alone would miss it.
    expect(lostContents(snap, status('def', 'unsaved', { lists: 5, runsComplete: 9 }))).toBe(true)
    expect(lostContents({ ...snap, contents: { lists: 0, sources: 0, runs: 0, variants: 0 } }, status('def', 'changed', { lists: 5 }))).toBe(false)
  })
})

describe('a partial undo is not silent', () => {
  it('lets a complete restore through and turns skipped items into a notice', () => {
    expect(() => checkRestored({ skipped: [] })).not.toThrow()
    expect(() => checkRestored(undefined)).not.toThrow()
    expect(() => checkRestored({ skipped: ['Run A: too big', 'Run B: too big', 'Run C: too big'] }))
      .toThrow(/only part of the data\. 3 items were not restored: Run A: too big; Run B: too big; \.\.\./)
  })
})
