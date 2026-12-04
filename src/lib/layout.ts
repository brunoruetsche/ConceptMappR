import ELK from 'elkjs/lib/elk.bundled.js';
import { forceCollide, forceLink, forceManyBody, forceSimulation, forceX, forceY, type SimulationLinkDatum, type SimulationNodeDatum } from 'd3-force';
import { nodeText, type ConceptData, type ConceptMap } from './model';

const elk = new ELK();

/** From this many concepts on, the organic layout uses a force simulation instead of ELK. */
const LARGE = 120;
/** From this many links per concept on, the organic layout also uses the force simulation. */
const DENSE = 3;

export type LayoutKind = 'hierarchical' | 'organic' | 'grid';

/** Rough node size before the browser has measured it (for import layouts). */
export const estimateSize = (d: ConceptData) => ({
  w: Math.min(240, Math.max(90, nodeText(d).length * d.fontSize * 0.55 + 36)),
  h: 26 + d.fontSize * 1.4 * Math.ceil((nodeText(d).length * d.fontSize * 0.55) / 200),
});

/** A map laid out automatically (e.g. after importing a file without positions). */
export async function layoutMap(map: ConceptMap, kind: LayoutKind = 'organic'): Promise<ConceptMap> {
  const pos = await computeLayout(
    kind,
    map.nodes.map((n) => ({ id: n.id, ...estimateSize(n.data) })),
    map.edges.map((e) => ({ id: e.id, source: e.source, target: e.target, label: e.data.label })),
  );
  return { ...map, nodes: map.nodes.map((n) => ({ ...n, position: pos.get(n.id) ?? n.position })) };
}

type Box = { id: string; w: number; h: number };

/** Returns top-left positions for each node id. */
export async function computeLayout(
  kind: LayoutKind,
  nodes: Box[],
  edges: { id: string; source: string; target: string; label: string }[],
): Promise<Map<string, { x: number; y: number }>> {
  if (kind === 'grid') {
    const cols = Math.max(1, Math.ceil(Math.sqrt(nodes.length)));
    return new Map(nodes.map((n, i) => [n.id, { x: (i % cols) * 220, y: Math.floor(i / cols) * 140 }]));
  }
  // Large maps (e.g. aggregated ones): ELK's layouts grow far too slow (9 s for 300 concepts,
  // a minute for 700), a force simulation takes well under a second. Dense maps (many links per
  // concept, typical for aggregated maps): the stress layout packs them into a tight ball that
  // overlap removal can only stretch into a column; the force simulation spreads them out.
  if (kind === 'organic' && (nodes.length > LARGE || edges.length > DENSE * nodes.length)) return forceLayout(nodes, edges);
  const ids = new Set(nodes.map((n) => n.id));
  const graph = await elk.layout({
    id: 'root',
    layoutOptions:
      kind === 'hierarchical'
        ? {
            'elk.algorithm': 'layered',
            'elk.direction': 'DOWN',
            'elk.layered.spacing.nodeNodeBetweenLayers': '90',
            'elk.spacing.nodeNode': '50',
            'elk.spacing.edgeLabel': '6',
            'elk.layered.nodePlacement.strategy': 'NETWORK_SIMPLEX',
            'elk.separateConnectedComponents': 'true',
            'elk.spacing.componentComponent': '80',
          }
        : { 'elk.algorithm': 'stress', 'elk.stress.desiredEdgeLength': '220' },
    children: nodes.map((n) => ({ id: n.id, width: n.w, height: n.h })),
    edges: edges
      .filter((e) => ids.has(e.source) && ids.has(e.target) && e.source !== e.target)
      .map((e) => ({
        id: e.id,
        sources: [e.source],
        targets: [e.target],
        // Only the layered layout makes room for linking phrases; the stress layout does not use them,
        // and with them it becomes about 45 times slower (24 s instead of 0.5 s for 65 concepts, 250 links).
        labels: kind === 'hierarchical' && e.label ? [{ text: e.label, width: e.label.length * 7 + 16, height: 22 }] : [],
      })),
  });
  const pos = new Map((graph.children ?? []).map((c) => [c.id, { x: c.x ?? 0, y: c.y ?? 0 }]));
  // The stress layout places concepts by link distance but may stack them; push overlaps apart.
  if (kind === 'organic') removeOverlaps(nodes, pos);
  return pos;
}

/**
 * Moves overlapping boxes apart (plus a margin), along the axis where they
 * overlap least, until none overlap. Keeps the overall arrangement.
 */
export function removeOverlaps(nodes: Box[], pos: Map<string, { x: number; y: number }>, margin = 24) {
  for (let round = 0; round < 200; round++) {
    let moved = false;
    for (let i = 0; i < nodes.length; i++) {
      for (let j = i + 1; j < nodes.length; j++) {
        const a = nodes[i];
        const b = nodes[j];
        const pa = pos.get(a.id);
        const pb = pos.get(b.id);
        if (!pa || !pb) continue;
        const dx = pb.x + b.w / 2 - (pa.x + a.w / 2);
        const dy = pb.y + b.h / 2 - (pa.y + a.h / 2);
        const ox = (a.w + b.w) / 2 + margin - Math.abs(dx);
        const oy = (a.h + b.h) / 2 + margin / 2 - Math.abs(dy);
        if (ox <= 0 || oy <= 0) continue;
        moved = true;
        // Half the overlap each, along the cheaper axis (with a tiny tie-breaker).
        if (ox < oy) {
          const s = (dx >= 0 ? 1 : -1) * (ox / 2 + 0.5);
          pa.x -= s;
          pb.x += s;
        } else {
          const s = (dy > 0 || (dy === 0 && i % 2 === 0) ? 1 : -1) * (oy / 2 + 0.5);
          pa.y -= s;
          pb.y += s;
        }
      }
    }
    if (!moved) return;
  }
}

/** Organic layout for large maps: a force simulation (d3-force), then overlaps removed. */
function forceLayout(nodes: Box[], edges: { source: string; target: string }[]) {
  type N = SimulationNodeDatum & Box;
  const sim: N[] = nodes.map((n) => ({ ...n }));
  const ids = new Set(nodes.map((n) => n.id));
  const links = edges.filter((e) => ids.has(e.source) && ids.has(e.target) && e.source !== e.target).map((e) => ({ source: e.source, target: e.target }));
  forceSimulation(sim)
    .force('link', forceLink<N, SimulationLinkDatum<N>>(links).id((d) => d.id).distance(230).strength(0.3))
    .force('charge', forceManyBody().strength(-1400))
    .force('collide', forceCollide<N>((d) => Math.hypot(d.w, d.h) / 2 + 12))
    .force('x', forceX(0).strength(0.04))
    .force('y', forceY(0).strength(0.04))
    .stop()
    .tick(300);
  const pos = new Map(sim.map((d) => [d.id, { x: (d.x ?? 0) - d.w / 2, y: (d.y ?? 0) - d.h / 2 }]));
  removeOverlaps(nodes, pos);
  return pos;
}
