import ELK from 'elkjs/lib/elk.bundled.js';

const elk = new ELK();

export type LayoutKind = 'hierarchical' | 'organic' | 'grid';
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
        labels: e.label ? [{ text: e.label, width: e.label.length * 7 + 16, height: 22 }] : [],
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
