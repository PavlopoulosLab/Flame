/**
 * The first name not yet used by a list of the workspace: the name itself, else "name (2)", "name (3)", …
 * (the same rule as the server's unique_list_name, so a suggested name is the one the server would give).
 */
export function freeListName(base: string, taken: Iterable<string>): string {
  const used = new Set(taken)
  const name = base.trim()
  if (!used.has(name)) return name
  let i = 2
  while (used.has(`${name} (${i})`)) i++
  return `${name} (${i})`
}
