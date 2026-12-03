import type { WorkspaceSummary } from '../api/types'

/**
 * A workspace with nothing in it yet: no lists, runs, custom gene sets, variant annotations or analyses (a
 * metabolite analysis still running has no run yet). A summary without the counts (an older server) is not
 * known to be empty, so it is not reused.
 */
export const isEmptyWorkspace = (s: Pick<WorkspaceSummary, 'lists' | 'runs' | 'sources' | 'variantCount' | 'analysisCount'>) =>
  !s.lists.length && !s.runs.length && !s.sources.length && s.variantCount === 0 && s.analysisCount === 0

/**
 * The workspace a "Start an analysis" or example link should open instead of creating a new one: this browser
 * session's last workspace, while it still exists and is empty (an example then loads into it). Null when there
 * is none, it was deleted or expired, or it already holds something, so a new workspace is created and the
 * user's work is never mixed with an example. Every new workspace counts toward the server's hourly limit.
 */
export async function reusableWorkspace(last: string | null, load: (id: string) => Promise<WorkspaceSummary>,
  isId: (x: string | null | undefined) => boolean): Promise<string | null> {
  if (!last || !isId(last)) return null
  try {
    return isEmptyWorkspace(await load(last)) ? last : null
  } catch {
    return null   // deleted, expired or unreachable: start a new one
  }
}
