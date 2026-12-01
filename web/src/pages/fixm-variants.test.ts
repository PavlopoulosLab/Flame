import { describe, expect, it, vi } from 'vitest'
import { chrCmp, chrOrder, traitVariantIds } from './Variants'

// The page's plotting modules need a browser; only the pure helpers are tested here.
vi.mock('../components/charts', () => ({ Plot: () => null }))
vi.mock('../components/viz', () => ({ CircosBundle: () => null }))

describe('variant plots for any species (M90)', () => {
  it('orders chromosomes above 22 numerically, then sex chromosomes and MT', () => {
    expect(chrOrder(['MT', '38', 'X', '2', '26', '1', 'Z', 'W', '2', 'Y', '10'])).toEqual(['1', '2', '10', '26', '38', 'X', 'Y', 'Z', 'W', 'MT'])
    expect(['26', '1', '38'].sort(chrCmp)).toEqual(['1', '26', '38'])
    expect(chrCmp('KI270728.1', 'MT')).toBeGreaterThan(0)
  })
})

describe('trait filter matches traits without regard to case (M89)', () => {
  it('collects the variants of every casing of a trait', () => {
    const ph = [
      { variant: 'rs1', trait: 'Type 2 diabetes' }, { variant: 'rs2', trait: 'type 2 diabetes' },
      { variant: 'rs3', trait: 'TYPE 2 DIABETES' }, { variant: 'rs4', trait: 'Asthma' },
    ]
    expect([...traitVariantIds(ph, 'Type 2 diabetes')].sort()).toEqual(['rs1', 'rs2', 'rs3'])
  })
})
