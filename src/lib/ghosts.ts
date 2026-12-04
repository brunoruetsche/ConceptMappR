// Suggested ("ghost") elements: dashed concepts and links that are not part
// of the map yet. They come from the comparison (what the reference has and
// the map does not) or from the assistant. They live in the same nodes/edges
// arrays as the real map and are told apart by their `type` and id prefix.
// Pure functions; the workspace (state.svelte.ts) keeps the state.

import type { Edge, Node } from '@xyflow/svelte';
import type { ComparisonResult } from './analysis';
import type { Suggestion } from './llm';
import { makeEdge, makeNode, nodeText, uid, type ConceptMap, type ConceptNode, type Direction, type LinkEdge } from './model';

export type GhostData = { label: string; rationale?: string; origin: 'compare' | 'assistant' };
export type GhostNode = Node<GhostData, 'ghost'>;
export type GhostEdgeData = { label: string; rationale?: string; origin: 'compare' | 'assistant'; direction?: Direction };
export type GhostEdge = Edge<GhostEdgeData, 'ghostLink'>;
export type AnyNode = ConceptNode | GhostNode;
export type AnyEdge = LinkEdge | GhostEdge;

/** An assistant suggestion plus the map elements it refers to or created. */
export type ResolvedSuggestion = Suggestion & {
  key: string;
  targetId?: string; // existing element concerned (relabel / flag) or anchor
  ghostNode?: string; // dashed concept created for add_concept
  ghostEdge?: string; // dashed link created for add_concept / add_link
};

type Point = { x: number; y: number };

export const isGhost = (id: string) => id.startsWith('ghost');
/** Ids of the suggestions for a reference concept or link that the map lacks. */
export const missingNodeId = (refId: string) => `ghost-c-${refId}`;
export const missingEdgeId = (refId: string) => `ghost-ce-${refId}`;

/** Free spot around an anchor (several angles/distances), else a row below the map. */
export function placeNear(concepts: ConceptNode[], anchor: Point | undefined, i: number, taken: Point[]): Point {
  const W = 170;
  const H = 70;
  const boxes = [
    ...concepts.map((n) => ({ x: n.position.x, y: n.position.y, w: n.measured?.width ?? 120, h: n.measured?.height ?? 44 })),
    ...taken.map((p) => ({ ...p, w: 140, h: 44 })),
  ];
  const free = (p: Point) => !boxes.some((b) => p.x < b.x + b.w + 30 && p.x + W > b.x - 30 && p.y < b.y + b.h + 20 && p.y + H > b.y - 20);
  if (anchor) {
    for (const r of [190, 260, 340, 430]) {
      for (let k = 0; k < 12; k++) {
        const a = Math.PI / 2 + (k % 2 ? 1 : -1) * Math.ceil(k / 2) * (Math.PI / 6);
        const p = { x: anchor.x + Math.cos(a) * r * 1.3, y: anchor.y + Math.sin(a) * r * 0.8 };
        if (free(p)) return p;
      }
    }
  }
  const maxY = Math.max(0, ...concepts.map((n) => n.position.y + (n.measured?.height ?? 50)));
  const minX = Math.min(0, ...concepts.map((n) => n.position.x));
  return { x: minX + (i % 5) * 200, y: maxY + 120 + Math.floor(i / 5) * 90 };
}

/** Replaces the ghosts of one origin; links to ghosts that are gone go too. */
export function withGhosts(nodes: AnyNode[], edges: AnyEdge[], origin: GhostData['origin'], gn: GhostNode[], ge: GhostEdge[]) {
  const keepN = nodes.filter((n) => !(n.type === 'ghost' && n.data.origin === origin));
  const keepIds = new Set(keepN.map((n) => n.id));
  return {
    nodes: [...keepN, ...gn],
    edges: [
      ...edges.filter((e) => !(e.type === 'ghostLink' && e.data?.origin === origin) && (!isGhost(e.source) || keepIds.has(e.source)) && (!isGhost(e.target) || keepIds.has(e.target))),
      ...ge,
    ],
  };
}

/**
 * The reference elements missing from the map, as dashed suggestions.
 * Suggestions attached to existing concepts are placed first, so chains of
 * missing concepts can anchor on each other; existing suggestions keep their
 * position (previous), dismissed ones are left out.
 */
export function missingGhosts(
  cmp: Pick<ComparisonResult, 'matchedTo' | 'missingNodes' | 'missingEdges'>,
  ref: Pick<ConceptMap, 'nodes' | 'edges'>,
  concepts: ConceptNode[],
  previous: Map<string, Point>,
  dismissed: { has(id: string): boolean },
): { nodes: GhostNode[]; edges: GhostEdge[] } {
  const ownOf = new Map<string, string>();
  for (const [own, r] of Object.entries(cmp.matchedTo)) if (!ownOf.has(r)) ownOf.set(r, own);
  const pos = new Map(concepts.map((n) => [n.id, n.position]));
  const gn: GhostNode[] = [];
  const taken: Point[] = [];
  const pending = [...cmp.missingNodes];
  const linkTo = (rid: string) => ref.edges.find((e) => (e.source === rid && ownOf.has(e.target)) || (e.target === rid && ownOf.has(e.source)));
  while (pending.length) {
    const idx = pending.findIndex((rid) => linkTo(rid));
    const rid = pending.splice(idx >= 0 ? idx : 0, 1)[0];
    const link = linkTo(rid);
    const anchor = link ? pos.get(ownOf.get(link.source === rid ? link.target : link.source)!) : undefined;
    const id = missingNodeId(rid);
    if (dismissed.has(id)) continue;
    const p = previous.get(id) ?? placeNear(concepts, anchor, gn.length, taken);
    taken.push(p);
    pos.set(id, p);
    gn.push({ id, type: 'ghost', position: p, data: { label: nodeText(ref.nodes.find((n) => n.id === rid)!.data), origin: 'compare', rationale: 'In the reference map' } });
    ownOf.set(rid, id);
  }
  const ge: GhostEdge[] = [];
  for (const rid of cmp.missingEdges) {
    const e = ref.edges.find((x) => x.id === rid)!;
    const s = ownOf.get(e.source);
    const t = ownOf.get(e.target);
    const id = missingEdgeId(rid);
    if (s && t && !dismissed.has(id)) ge.push({ id, type: 'ghostLink', source: s, target: t, data: { label: e.data.label, origin: 'compare', direction: e.data.direction } });
  }
  return { nodes: gn, edges: ge };
}

/** Whether a missing reference element was dismissed (a link also when one of its missing concepts was). */
export function isDismissedRef(
  kind: 'node' | 'edge',
  refId: string,
  dismissed: { has(id: string): boolean },
  ref: Pick<ConceptMap, 'edges'> | null,
  missingNodes: string[],
): boolean {
  if (kind === 'node') return dismissed.has(missingNodeId(refId));
  if (dismissed.has(missingEdgeId(refId))) return true;
  const e = ref?.edges.find((x) => x.id === refId);
  const missing = new Set(missingNodes);
  return !!e && [e.source, e.target].some((n) => missing.has(n) && dismissed.has(missingNodeId(n)));
}

/**
 * Turns a suggestion into real map elements. Accepting a link also accepts
 * the suggested concepts it connects. Returns the new arrays and which real
 * element came from which suggestion.
 */
export function acceptGhostIn(nodes: AnyNode[], edges: AnyEdge[], id: string): { nodes: AnyNode[]; edges: AnyEdge[]; created: Map<string, string> } {
  const idMap = new Map<string, string>(); // ghost concept -> new concept
  const created = new Map<string, string>(); // new element -> ghost
  const newNodes: ConceptNode[] = [];
  const newEdges: LinkEdge[] = [];
  const acceptNode = (gid: string) => {
    if (!isGhost(gid)) return gid;
    if (idMap.has(gid)) return idMap.get(gid)!;
    const g = nodes.find((x) => x.id === gid) as GhostNode;
    const n = makeNode(g.data.label, g.position);
    newNodes.push(n);
    idMap.set(gid, n.id);
    return n.id;
  };
  const ge = edges.find((e): e is GhostEdge => e.id === id && e.type === 'ghostLink');
  if (ge) {
    const e = makeEdge(acceptNode(ge.source), acceptNode(ge.target), { label: ge.data!.label, direction: ge.data!.direction ?? 'forward' });
    newEdges.push(e);
    created.set(e.id, id);
  } else acceptNode(id);
  for (const [gid, real] of idMap) created.set(real, gid);
  return {
    nodes: [...nodes.filter((n) => !idMap.has(n.id)), ...newNodes],
    edges: [
      ...edges.filter((e) => e.id !== id).map((e) => (idMap.has(e.source) || idMap.has(e.target) ? { ...e, source: idMap.get(e.source) ?? e.source, target: idMap.get(e.target) ?? e.target } : e)),
      ...newEdges,
    ],
    created,
  };
}

// --- Assistant suggestions ----------------------------------------------------------

const norm = (s: string) => s.toLowerCase().replace(/\s+/g, ' ').trim();

/** The concept a suggestion means by its label: the same label, else one containing it (or contained in it). */
export function findConcept(concepts: ConceptNode[], label?: string) {
  if (!label) return undefined;
  const l = norm(label);
  return concepts.find((n) => norm(n.data.label) === l)
    ?? concepts.find((n) => n.data.label && (norm(n.data.label).includes(l) || l.includes(norm(n.data.label))));
}

/** The element a suggestion targets: “A -> B” for a link, else a concept or a linking phrase. */
function findTarget(concepts: ConceptNode[], links: LinkEdge[], target: string) {
  const parts = target.split(/\s*(?:->|→|—>|-->)\s*/);
  if (parts.length === 2) {
    const s = findConcept(concepts, parts[0]);
    const t = findConcept(concepts, parts[1]);
    const e = s && t && links.find((x) => (x.source === s.id && x.target === t.id) || (x.source === t.id && x.target === s.id));
    if (e) return e.id;
  }
  return findConcept(concepts, target)?.id ?? links.find((e) => e.data!.label.toLowerCase() === target.toLowerCase())?.id;
}

/** Places the assistant's suggestions on the map: dashed concepts and links, and label proposals. */
export function resolveSuggestions(list: Suggestion[], concepts: ConceptNode[], links: LinkEdge[]) {
  const gn: GhostNode[] = [];
  const ge: GhostEdge[] = [];
  const taken: Point[] = [];
  const resolved = list.map((s, i): ResolvedSuggestion => {
    const key = uid('s');
    if (s.type === 'add_concept') {
      const anchor = findConcept(concepts, s.connect_to);
      const ghostNode = `ghost-a-${uid('x')}`;
      const p = placeNear(concepts, anchor?.position, i, taken);
      taken.push(p);
      gn.push({ id: ghostNode, type: 'ghost', position: p, data: { label: s.label, origin: 'assistant', rationale: s.rationale } });
      let ghostEdge: string | undefined;
      if (anchor) {
        ghostEdge = `ghost-ae-${uid('x')}`;
        ge.push({ id: ghostEdge, type: 'ghostLink', source: anchor.id, target: ghostNode, data: { label: s.linking_phrase ?? '', origin: 'assistant', rationale: s.rationale } });
      }
      return { ...s, key, targetId: anchor?.id, ghostNode, ghostEdge };
    }
    if (s.type === 'add_link') {
      const a = findConcept(concepts, s.from);
      const b = findConcept(concepts, s.to);
      if (a && b && a.id !== b.id) {
        const ghostEdge = `ghost-ae-${uid('x')}`;
        ge.push({ id: ghostEdge, type: 'ghostLink', source: a.id, target: b.id, data: { label: s.linking_phrase ?? '', origin: 'assistant', rationale: s.rationale } });
        return { ...s, key, targetId: a.id, ghostEdge };
      }
      return { ...s, key, targetId: a?.id ?? b?.id };
    }
    return { ...s, key, targetId: findTarget(concepts, links, s.target) };
  });
  const relabels: Record<string, { label: string; rationale?: string }> = {};
  for (const r of resolved) if (r.type === 'relabel' && r.targetId) relabels[r.targetId] = { label: r.new_label, rationale: r.rationale };
  return { resolved, nodes: gn, edges: ge, relabels };
}
