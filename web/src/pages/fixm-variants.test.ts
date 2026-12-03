import { describe, expect, it, vi } from 'vitest'
import { chrCmp, chrOrder, genomeOmittedNote, genomePlaced, isPrimaryChr, traitVariantIds } from './Variants'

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

describe('genome plots leave out alternative haplotypes and patches, and say how many', () => {
  it('keeps primary chromosomes of any species only', () => {
    expect(['1', '22', '38', 'X', 'Y', 'Z', 'W', 'MT'].every(isPrimaryChr)).toBe(true)
    expect(['HSCHR6_MHC_COX_CTG1', 'HG1257_PATCH', 'KI270728.1', '', null, undefined].some(isPrimaryChr)).toBe(false)
  })
  it('counts the left-out variants against those with a position', () => {
    const vs = [{ id: 'rs1', chr: '6', pos: 32610753 }, { id: 'rs2', chr: 'HSCHR6_MHC_COX_CTG1', pos: 4029129 }, { id: 'rs3', chr: '19', pos: 1 }, { id: 'rs4', chr: '', pos: 0 }]
    const r = genomePlaced(vs)
    expect(r.shown.map((v) => v.chr)).toEqual(['6', '19'])
    expect([r.total, r.omitted]).toEqual([3, 1])
    expect(genomeOmittedNote(2, 3)).toBe('Showing 2 of 3 variants: 1 maps only to alternative haplotypes, patches or unplaced scaffolds and is left out of this plot (still in the variants table).')
    expect(genomeOmittedNote(1980, 1985)).toContain('Showing 1,980 of 1,985 variants: 5 map only')
    expect(genomeOmittedNote(3, 3)).toBeNull()
  })
  it('does not count a second mapping of a variant already on a chromosome (older saved analyses)', () => {
    const vs = [
      { input: 'rs1', chr: '6', pos: 32610753 }, { input: 'rs1', chr: 'HSCHR6_MHC_COX_CTG1', pos: 4029129 },
      { input: 'rs1', chr: 'HSCHR6_MHC_DBB_CTG1', pos: 3849122 },
      { input: 'rs2', chr: 'HSCHR6_MHC_QBL_CTG1', pos: 100 }, { input: 'rs2', chr: 'HSCHR6_MHC_SSTO_CTG1', pos: 200 },
    ]
    const r = genomePlaced(vs)
    expect(r.shown.map((v) => v.input)).toEqual(['rs1'])
    expect([r.total, r.omitted]).toEqual([2, 1])
  })
  it('counts a variant at two primary loci once in the note (shown and total are distinct variants)', () => {
    const vs = [
      { input: 'a', chr: '1', pos: 100 }, { input: 'a', chr: '2', pos: 200 },
      { input: 'b', chr: 'HSCHR6_MHC_COX_CTG1', pos: 300 },
    ]
    const r = genomePlaced(vs)
    expect(r.shown).toHaveLength(2)                  // both loci are drawn
    expect([r.shownCount, r.total, r.omitted]).toEqual([1, 2, 1])
    expect(genomeOmittedNote(r.shownCount, r.total)).toContain('Showing 1 of 2 variants: 1 maps only')
  })
})
