import { describe, expect, it } from 'vitest'
import { freeListName } from './listName'

describe('freeListName', () => {
  it('keeps a name no list uses', () => {
    expect(freeListName('My genes', [])).toBe('My genes')
    expect(freeListName('My genes', ['Other'])).toBe('My genes')
  })
  it('numbers a name in use from 2, skipping numbers in use', () => {
    expect(freeListName('My genes', ['My genes'])).toBe('My genes (2)')
    expect(freeListName('My genes', ['My genes', 'My genes (2)', 'My genes (3)'])).toBe('My genes (4)')
    expect(freeListName('My genes', ['My genes', 'My genes (3)'])).toBe('My genes (2)')
  })
  it('compares names exactly, as the server does', () => {
    expect(freeListName('My genes', ['my genes'])).toBe('My genes')
    expect(freeListName(' My genes ', ['My genes'])).toBe('My genes (2)')
  })
})
