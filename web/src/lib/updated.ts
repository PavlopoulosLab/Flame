/** When this version of Flame was last updated: an ISO 8601 time set at build time (vite.config.ts). */
export const UPDATED: string = typeof __FLAME_UPDATED__ === 'string' ? __FLAME_UPDATED__ : ''

/** "2 December 2026 at 13:52" in the reader's time zone, or '' when the time is missing or not a date. */
export function formatUpdated(iso: string, timeZone?: string): string {
  const d = new Date(iso)
  if (!iso || Number.isNaN(d.getTime())) return ''
  return new Intl.DateTimeFormat('en-GB', { day: 'numeric', month: 'long', year: 'numeric', hour: '2-digit', minute: '2-digit', timeZone }).format(d)
}
