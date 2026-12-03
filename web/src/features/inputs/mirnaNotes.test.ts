import { describe, expect, it, vi } from 'vitest'
import { mirnaTruncatedNote } from './InputModal'

vi.mock('plotly.js-dist-min', () => ({ default: {} }))
vi.mock('../../components/charts', () => ({ Plot: () => null, NetworkGraph: () => null }))

describe('mirnaTruncatedNote (review 2026-12-03, rows past miREvidence\'s deepest page)', () => {
  it('says nothing when no microRNA was cut', () => {
    expect(mirnaTruncatedNote(undefined)).toBeNull()
    expect(mirnaTruncatedNote([])).toBeNull()
  })
  it('gives shown of total for each microRNA that was cut', () => {
    const note = mirnaTruncatedNote([{ mirna: 'hsa-miR-21-5p', read: 101000, total: 130000 }, { mirna: 'hsa-miR-155-5p', read: 101000, total: 102500 }])!
    expect(note).toContain('at most 101,000 interactions per microRNA')
    expect(note).toContain('hsa-miR-21-5p (101,000 of 130,000)')
    expect(note).toContain('hsa-miR-155-5p (101,000 of 102,500)')
    expect(note).toContain('left out')
    for (const s of note.split(/(?<=\.) /)) expect(s.length).toBeLessThan(250)
  })
})
