import { describe, expect, it } from 'vitest'
import { kmArrays, kmDelimited, kmTables, requestGate, textSig, type KmData } from './kmExport'

// What the server sends (auto_unbox) for a group with one time and one censored sample: scalars, not arrays.
const raw = {
  ticks: [0, 20], logrank: { chisq: 3.1, df: 2, p: 0.21 }, hr: null,
  groups: [
    { group: 'I', n: 3, events: 2, median: 12, time: [5, 12, 30], surv: [0.667, 0.333, 0.333], lower: [0.1, 0.01, 0.01], upper: [0.9, 0.8, 0.8], nrisk: [3, 2, 1], nevent: [1, 1, 0], ncens: [0, 0, 1], censorTime: 30, censorSurv: 0.333, atRisk: [3, 1] },
    { group: 'IVB', n: 1, events: 0, median: null, time: 8, surv: 1, lower: null, upper: null, nrisk: 1, nevent: 0, ncens: 1, censorTime: 8, censorSurv: 1, atRisk: [1, 0] },
  ],
} as unknown as KmData & { groups: { censorTime: number[]; censorSurv: number[] }[] }

describe('M13: a KM group with one time point', () => {
  it('kmArrays turns the scalars back into arrays and leaves arrays alone', () => {
    const r = kmArrays(raw)
    expect(r.groups[1]).toMatchObject({ time: [8], surv: [1], lower: [null], upper: [null], nrisk: [1], nevent: [0], ncens: [1], censorTime: [8], censorSurv: [1], n: 1, median: null })
    expect(r.groups[0].time).toEqual([5, 12, 30])
    expect(r.groups[0].censorTime).toEqual([30])
    expect(r.ticks).toEqual([0, 20])
    expect(r.logrank).toBe(raw.logrank)
  })
  it('the tables (Excel, CSV, TSV) are built without throwing', () => {
    const [curves] = kmTables(raw, 'Time')
    expect(curves.rows).toHaveLength(4)
    expect(curves.rows[3]).toEqual(['IVB', 8, 1, 0, 1, 1, null, null])
    expect(kmDelimited(curves, ',').split('\r\n')[4]).toBe('IVB,8,1,0,1,1,,')
  })
})

describe('M14: the KM request key follows the whole table', () => {
  it('an edit that keeps the length and the first 200 characters changes the signature', () => {
    const head = 'sample\tOS_MONTHS\tOS_STATUS\n' + 'x'.repeat(300)
    const a = head + '\nT1\t23.8\t0', b = head + '\nT1\t23.8\t1', c = head + '\nT1\t24.1\t0'
    expect(textSig(a)).not.toBe(textSig(b))
    expect(textSig(a)).not.toBe(textSig(c))
    expect(textSig(a)).toBe(textSig(head + '\nT1\t23.8\t0'))
    expect(textSig('')).toBe(textSig(''))
  })
})

describe('M17: a Cox answer for old inputs is dropped', () => {
  it('only the newest run is current, and an input change makes it stale', () => {
    const g = requestGate()
    const first = g.next()
    expect(g.isCurrent(first)).toBe(true)
    g.drop()                                  // the Time column changed while the run was in flight
    expect(g.isCurrent(first)).toBe(false)
    const second = g.next()
    expect(g.isCurrent(second)).toBe(true)
    expect(g.isCurrent(first)).toBe(false)
  })
})
