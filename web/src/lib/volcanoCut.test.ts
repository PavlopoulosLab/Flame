import { describe, expect, it } from 'vitest'
import { cutSigns, volcanoStatus } from './volcanoCut'

describe('volcano cut-offs', () => {
  it('counts genes exactly on a cut-off only when asked to', () => {
    const on = [{ pvalue: 0.01, logfc: 1 }, { pvalue: 0.01, logfc: -1 }, { pvalue: 0.05, logfc: 2 }]
    expect(on.map((x) => volcanoStatus(x, 0.05, 1, true))).toEqual(['up', 'down', 'up'])
    expect(on.map((x) => volcanoStatus(x, 0.05, 1, false))).toEqual(['ns', 'ns', 'ns'])
  })
  it('never puts an unchanged gene in both directions', () => {
    for (const inc of [true, false]) expect(volcanoStatus({ pvalue: 0.01, logfc: 0 }, 0.05, 0, inc)).toBe('ns')
  })
  it('older lists keep their signs', () => {
    expect(cutSigns(undefined)).toEqual({ p: '<', above: '>', below: '<' })
    expect(cutSigns(1).above).toBe('≥')
    expect(cutSigns(0).above).toBe('>')
  })
})
