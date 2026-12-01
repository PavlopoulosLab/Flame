import { describe, expect, it } from 'vitest'
import { jsonBytes, lostContents, tooBigToRestore, type SessionStatus } from './Session'

const status = (counts: Partial<SessionStatus['counts']>, state: SessionStatus['state'] = 'saved'): SessionStatus => ({
  created: 0, lastActive: 0, expires: 0, retentionDays: 30, lastSaved: null, state, storageBytes: 0, maxSessionBytes: 100,
  counts: { lists: 0, maxLists: 10, sources: 0, runsComplete: 0, runsActive: 0, runsFailed: 0, variantAnalyses: 0, variantActive: 0, analyses: 0, ...counts },
})

describe('session undo safety (H17, H26)', () => {
  it('measures the JSON body in UTF-8 bytes, as the server limit does', () => {
    expect(jsonBytes({ a: 'é' })).toBe(JSON.stringify({ a: 'é' }).length + 1)
    expect(jsonBytes('abc')).toBe(3)
  })
  it('flags a snapshot the server would refuse to import again', () => {
    const snap = { format: 'flame-session', runs: ['x'.repeat(200)] }
    expect(tooBigToRestore(snap, 100)).toBe(true)
    expect(tooBigToRestore(snap, 10_000)).toBe(false)
  })
  it('offers the restore when a failed replace changed the workspace or left less than the snapshot held', () => {
    const snap = { format: 'flame-session', contents: { lists: 2, sources: 0, runs: 3, variants: 0, analyses: 1 } }
    expect(lostContents(snap, status({ lists: 2, runsComplete: 3, analyses: 1 }))).toBe(false)   // rolled back: nothing lost
    expect(lostContents(snap, status({ lists: 1, runsComplete: 0 }))).toBe(true)                 // wiped and partly imported
    expect(lostContents(snap, null)).toBe(true)                                                  // cannot tell
    expect(lostContents(snap, status({ lists: 5, runsComplete: 10, analyses: 1 }, 'changed'))).toBe(true)  // committed, client saw an error
    expect(lostContents({ contents: { lists: 0, sources: 0, runs: 0, variants: 0 } }, status({ lists: 5 }, 'changed'))).toBe(false)  // nothing to lose
  })
})
