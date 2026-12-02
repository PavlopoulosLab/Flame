import { describe, expect, it } from 'vitest'
import { formatUpdated, UPDATED } from './updated'

describe('last updated', () => {
  it('is set at build time to a valid date', () => {
    expect(Number.isNaN(new Date(UPDATED).getTime())).toBe(false)
  })
  it('formats as day, month name, year and time', () => {
    expect(formatUpdated('2026-12-02T13:52:00Z', 'UTC')).toBe('2 December 2026 at 13:52')
    expect(formatUpdated('2026-12-02T13:52:00+02:00', 'UTC')).toBe('2 December 2026 at 11:52')
  })
  it('is empty for a missing or broken time', () => {
    expect(formatUpdated('')).toBe('')
    expect(formatUpdated('not a date')).toBe('')
  })
})
