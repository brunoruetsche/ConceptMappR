// How Analyze and Compare mark the map: a colored badge at the top right of
// each concept (the concept keeps its look) and colored links. The colors are
// shared with the bars and legends of the panels.

import type { CentralityKey, ComparisonResult, Measures } from './analysis';
import { nodeText, scaleColor, type ConceptMap, type LinkEdge } from './model';
import { t } from './i18n.svelte';

export type NodeOverlay = { badge?: string; badgeColor?: string; badgeText?: string; title?: string };
export type EdgeOverlay = { color?: string };

/** Names of the centrality measures (translated with t()). */
export const MEASURE_NAMES: Record<CentralityKey, string> = { degree: 'Degree', betweenness: 'Betweenness', closeness: 'Closeness' };

/** Analyze: the value of the measure as a number, darker for higher values; isolated concepts grey. */
export function measureBadges(m: Measures, measure: CentralityKey): Record<string, NodeOverlay> {
  const no: Record<string, NodeOverlay> = {};
  const vals = m[measure];
  const max = Math.max(...Object.values(vals), 1e-9);
  for (const [id, v] of Object.entries(vals)) {
    const c = scaleColor(v / max);
    no[id] = m.degree[id] === 0
      ? { badge: '0', badgeColor: '#cbd5e1', badgeText: '#334155', title: t('Isolated concept') }
      : {
          badge: Number.isInteger(v) ? String(v) : v.toFixed(2),
          badgeColor: c.background,
          badgeText: c.text,
          title: `${t(MEASURE_NAMES[measure])}: ${v.toFixed(3)}\n${t('Darker for higher values.')}`,
        };
  }
  return no;
}

/** Compare: ✓ the same, ≈ similar (typos or LLM), ≠ only in my map. */
export function comparisonBadges(cmp: ComparisonResult, ref: Pick<ConceptMap, 'nodes'>): Record<string, NodeOverlay> {
  const no: Record<string, NodeOverlay> = {};
  for (const [id, s] of Object.entries(cmp.nodeStatus)) {
    const kind = cmp.matchKind[id];
    if (s === 'extra') no[id] = { badge: '≠', badgeColor: 'var(--extra)', badgeText: '#fff', title: t('Not in reference map') };
    else if (kind === 'exact') no[id] = { badge: '✓', badgeColor: 'var(--ok)', badgeText: '#fff', title: t('Also in reference map') };
    else {
      const other = ref.nodes.find((n) => n.id === cmp.matchedTo[id]);
      no[id] = { badge: '≈', badgeColor: 'var(--fuzzy)', badgeText: '#fff', title: t(kind === 'llm' ? 'Matched by the LLM: “{label}”' : 'Matched despite typos: “{label}”', { label: other ? nodeText(other.data) : '' }) };
    }
  }
  return no;
}

/** Compare: green the same; blue similar (a concept or the linking phrase matched via typos or the LLM); orange only in my map. */
export function comparisonLinkColors(cmp: ComparisonResult, links: LinkEdge[]): Record<string, EdgeOverlay> {
  const eo: Record<string, EdgeOverlay> = {};
  const exact = (id: string) => cmp.matchKind[id] === 'exact';
  for (const e of links) {
    const s = cmp.edgeStatus[e.id];
    if (!s) continue;
    eo[e.id] = { color: s !== 'shared' ? 'var(--extra)' : cmp.edgeKind[e.id] === 'concepts' && exact(e.source) && exact(e.target) ? 'var(--ok)' : 'var(--fuzzy)' };
  }
  return eo;
}
