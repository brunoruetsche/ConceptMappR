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
  return new Map((graph.children ?? []).map((c) => [c.id, { x: c.x ?? 0, y: c.y ?? 0 }]));
}
