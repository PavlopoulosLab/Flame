import { afterEach, describe, expect, it, vi } from 'vitest'
import { followTheme } from './Shell'

// L102: the theme button follows the page when a session file sets the theme.
describe('theme button', () => {
  afterEach(() => { vi.unstubAllGlobals() })
  it('picks up a theme set from outside and stops when cleaned up', () => {
    let fire = () => {}
    const observe = vi.fn(), disconnect = vi.fn()
    vi.stubGlobal('MutationObserver', class { constructor(cb: () => void) { fire = cb } observe = observe; disconnect = disconnect })
    let attr: string | null = null
    const root = { getAttribute: () => attr } as unknown as Element
    const set = vi.fn()
    const stop = followTheme(root, set)
    expect(observe).toHaveBeenCalledWith(root, { attributes: true, attributeFilter: ['data-theme'] })
    attr = 'dark'; fire()
    expect(set).toHaveBeenLastCalledWith('dark')
    attr = null; fire()
    expect(set).toHaveBeenLastCalledWith('light')
    stop()
    expect(disconnect).toHaveBeenCalled()
  })
})
