import { describe, expect, it, vi } from 'vitest'

// Other IDs of the entities found in a PDF or CSV: a look-up the server could not finish (PubChem did
// not answer) must reach the user, and must not be kept as if it were complete.
vi.mock('./InputModal', () => ({ SaveList: () => null }))
vi.mock('../../api/client', () => ({ api: () => Promise.reject(new Error('not used')), saveText: () => {} }))

const { fetchXrefs, xrefsFailedNote } = await import('./entityUi')

describe('other IDs of genes and chemicals', () => {
  it('counts the IDs the server could not look up, per type', async () => {
    const asked: unknown[] = []
    const r = await fetchXrefs({ genes: ['G1'], chemicals: ['C1', 'C2', 'C3'] }, 9606, async (body): Promise<{ xrefs?: Record<string, { db: string; id: string; url: string }[]>; failed?: string[] }> => {
      asked.push(body)
      return body.kind === 'genes'
        ? { xrefs: { G1: [{ db: 'NCBI Gene', id: '7157', url: '' }] }, failed: [] }
        : { xrefs: { C1: [{ db: 'PubChem CID', id: '1', url: '' }], C2: [{ db: 'PubChem CID', id: '2', url: '' }] }, failed: ['C2', 'C3'] }
    })
    expect(asked).toEqual([{ kind: 'genes', ids: ['G1'], organismTaxId: 9606 }, { kind: 'chemicals', ids: ['C1', 'C2', 'C3'], organismTaxId: 9606 }])
    expect(r.xrefs.get('genes\u0001G1')?.[0].id).toBe('7157')
    expect(r.asked).toEqual({ genes: 1, chemicals: 3 })
    expect(r.failed).toEqual({ chemicals: 2 })
    expect(xrefsFailedNote(r)).toBe("The other IDs of 2 of 3 chemicals could not be looked up (the service did not answer), so they have the tagger's ID only. Press Look up again to retry.")
  })

  it('says nothing when every look-up worked, or the server is older and sends no failed list', async () => {
    const r = await fetchXrefs({ chemicals: ['C1'] }, 9606, async () => ({ xrefs: { C1: [] } }))
    expect(r.failed).toEqual({})
    expect(xrefsFailedNote(r)).toBeNull()
  })

  it('asks in requests of at most 2,000 IDs and adds up the failures', async () => {
    const ids = Array.from({ length: 4500 }, (_, i) => `C${i}`)
    const sizes: number[] = []
    const r = await fetchXrefs({ chemicals: ids }, 9606, async (body) => { sizes.push(body.ids.length); return { xrefs: {}, failed: body.ids.slice(0, 1) } })
    expect(sizes).toEqual([2000, 2000, 500])
    expect(xrefsFailedNote(r)).toMatch(/^The other IDs of 3 of 4,500 chemicals could not be looked up/)
  })
})
