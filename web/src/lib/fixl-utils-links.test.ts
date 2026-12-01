import { describe, expect, it } from 'vitest'
import { geneLinks, regionLinks, variantLinks } from './links'

const ucsc = (l: { label: string; url: string }[]) => l.find((x) => x.label === 'UCSC Genome Browser')?.url

// L98: VEP positions are on Ensembl's assembly; UCSC galGal6 and canFam6 are other assemblies.
describe('UCSC region links (L98)', () => {
  it('makes no UCSC region link for chicken or dog', () => {
    expect(ucsc(regionLinks('1', 5_000_000, 9031))).toBeUndefined()
    expect(ucsc(regionLinks('1', 5_000_000, 9615))).toBeUndefined()
    expect(ucsc(variantLinks({ id: 'rs1', chr: '1', pos: 5_000_000 }, 9615))).toBeUndefined()
    expect(regionLinks('1', 5_000_000, 9031).map((l) => l.label)).toContain('Ensembl genome browser')
  })
  it('keeps UCSC region links where the assemblies match, and symbol links for chicken and dog', () => {
    expect(ucsc(regionLinks('17', 7_675_000, 9606))).toContain('db=hg38&position=chr17:7674950-7675050')
    expect(ucsc(regionLinks('11', 1_000, 10090))).toContain('db=mm39')
    expect(ucsc(geneLinks('BRCA2', 9031))).toContain('db=galGal6')
    expect(ucsc(geneLinks('BRCA2', 9615))).toContain('db=canFam6')
  })
})
