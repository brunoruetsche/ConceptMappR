// Concepts with the same label (spaces tidied, case ignored), and merging
// concepts into one. Pure functions; used by the workspace.

import { nodeText, type ConceptNode } from './model';
import type { AnyEdge, AnyNode } from './ghosts';

/** How labels are compared for duplicates: spaces tidied, case ignored. */
export const labelKey = (label: string) => label.replace(/\s+/g, ' ').trim().toLowerCase();

/** Another concept that already has this label (or null). */
export function twinOf(concepts: ConceptNode[], id: string, label: string) {
  const k = labelKey(label);
  return k ? (concepts.find((c) => c.id !== id && labelKey(c.data.label) === k) ?? null) : null;
}

/** Concepts whose label occurs more than once: label and ids, in map order (the oldest first). */
export function duplicateGroups(concepts: ConceptNode[]): { label: string; ids: string[] }[] {
  const groups = new Map<string, string[]>();
  for (const c of concepts) {
    const k = labelKey(c.data.label);
    if (k) groups.set(k, [...(groups.get(k) ?? []), c.id]);
  }
  return [...groups.values()]
    .filter((ids) => ids.length > 1)
    .map((ids) => ({ label: nodeText(concepts.find((c) => c.id === ids[0])!.data), ids }));
}

/** Merges each dropped concept into the kept one: its links move over, duplicate links and self-links go. */
export function mergeInto(nodes: AnyNode[], edges: AnyEdge[], pairs: [keep: string, drop: string][]) {
  const into = new Map(pairs.map(([k, d]) => [d, k]));
  const seen = new Set<string>();
  return {
    nodes: nodes.filter((n) => !into.has(n.id)),
    edges: edges
      .map((e) => ({ ...e, source: into.get(e.source) ?? e.source, target: into.get(e.target) ?? e.target }))
      .filter((e) => {
        if (e.source === e.target) return false;
        if (e.type !== 'link') return true;
        const k = `${e.source}|${e.target}|${labelKey(e.data!.label)}|${e.data!.direction}`;
        if (seen.has(k)) return false;
        seen.add(k);
        return true;
      }) as AnyEdge[],
  };
}
