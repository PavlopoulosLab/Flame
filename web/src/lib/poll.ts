/**
 * How often the page asks the server about jobs that are still running. A job that has just started is checked
 * every 1.2 s, so quick runs (most finish in seconds) still feel instant; a job that has been running for a while
 * is checked less and less often. Every open page polls the one API process, so this keeps it responsive when
 * many people have long runs going at once.
 */
export function pollDelay(ageSeconds: number): number {
  if (ageSeconds < 15) return 1200
  if (ageSeconds < 60) return 2500
  if (ageSeconds < 300) return 5000
  return 10000
}

const ACTIVE = new Set(['queued', 'running'])
const firstSeen = new Map<string, number>()   // job key -> when this page first saw it running (ms)

/**
 * The refetch interval for a set of jobs: false when none is queued or running, else the delay for the youngest
 * active one (a job the user has just started gets fast updates). Ages are measured from when this page first saw
 * each job, so they do not depend on the server's clock. `scope` keeps job ids of different workspaces apart.
 */
export function activeJobsDelay(scope: string, jobs: readonly { id: string; status: string }[], now = Date.now()): number | false {
  const active = jobs.filter((j) => ACTIVE.has(j.status))
  for (const j of jobs) if (!ACTIVE.has(j.status)) firstSeen.delete(`${scope}:${j.id}`)
  if (!active.length) return false
  let youngest = Infinity
  for (const j of active) {
    const key = `${scope}:${j.id}`
    if (!firstSeen.has(key)) firstSeen.set(key, now)
    youngest = Math.min(youngest, (now - firstSeen.get(key)!) / 1000)
  }
  return pollDelay(youngest)
}
