import type { InternalNode } from '@xyflow/svelte';
import type { ConceptData, Shape } from './model';

// Floating edges: attach to the node outline (respecting its shape) instead of
// fixed handles; curve apart when two concepts are linked in both directions.

type Pt = { x: number; y: number };
type Geo = { c: Pt; a: number; b: number; shape: Shape; top: number };

function geometry(n: InternalNode): Geo {
  const w = n.measured.width ?? 0;
  const h = n.measured.height ?? 0;
  const p = n.internals.positionAbsolute;
  const shape = ((n.data as Partial<ConceptData>).shape ?? 'rounded') as Shape;
  return { c: { x: p.x + w / 2, y: p.y + h / 2 }, a: w / 2, b: h / 2, shape, top: p.y };
}

function border(g: Geo, towards: Pt, gap = 2): Pt {
  const dx = towards.x - g.c.x;
  const dy = towards.y - g.c.y;
  if (!dx && !dy) return g.c;
  const a = g.a + gap;
  const b = g.b + gap;
  let t: number;
  if (g.shape === 'ellipse') t = 1 / Math.sqrt((dx / a) ** 2 + (dy / b) ** 2);
  else if (g.shape === 'diamond') t = 1 / (Math.abs(dx) / a + Math.abs(dy) / b);
  else t = Math.min(a / Math.abs(dx || 1e-9), b / Math.abs(dy || 1e-9));
  return { x: g.c.x + dx * t, y: g.c.y + dy * t };
}

const unit = (from: Pt, to: Pt) => {
  const l = Math.hypot(to.x - from.x, to.y - from.y) || 1;
  return { x: (to.x - from.x) / l, y: (to.y - from.y) / l };
};

export type EdgeGeometry = {
  path: string;
  label: Pt;
  end: { p: Pt; dir: Pt }; // arrow at target
  start: { p: Pt; dir: Pt }; // arrow at source (bidirectional links)
};

export function floatingPath(s: InternalNode, t: InternalNode, reversed: boolean): EdgeGeometry {
  const gs = geometry(s);
  if (s.id === t.id) {
    const y = gs.top;
    const x = gs.c.x;
    const p1 = { x: x - 14, y };
    const p2 = { x: x + 14, y };
    const c1 = { x: x - 60, y: y - 80 };
    const c2 = { x: x + 60, y: y - 80 };
    return {
      path: `M ${p1.x} ${p1.y} C ${c1.x} ${c1.y}, ${c2.x} ${c2.y}, ${p2.x} ${p2.y}`,
      label: { x, y: y - 62 },
      end: { p: p2, dir: unit(c2, p2) },
      start: { p: p1, dir: unit(c1, p1) },
    };
  }
  const gt = geometry(t);
  if (!reversed) {
    const p1 = border(gs, gt.c);
    const p2 = border(gt, gs.c);
    return {
      path: `M ${p1.x} ${p1.y} L ${p2.x} ${p2.y}`,
      label: { x: (p1.x + p2.x) / 2, y: (p1.y + p2.y) / 2 },
      end: { p: p2, dir: unit(p1, p2) },
      start: { p: p1, dir: unit(p2, p1) },
    };
  }
  const d = unit(gs.c, gt.c);
  const ctrl = { x: (gs.c.x + gt.c.x) / 2 - d.y * 45, y: (gs.c.y + gt.c.y) / 2 + d.x * 45 };
  const p1 = border(gs, ctrl);
  const p2 = border(gt, ctrl);
  return {
    path: `M ${p1.x} ${p1.y} Q ${ctrl.x} ${ctrl.y} ${p2.x} ${p2.y}`,
    label: { x: 0.25 * p1.x + 0.5 * ctrl.x + 0.25 * p2.x, y: 0.25 * p1.y + 0.5 * ctrl.y + 0.25 * p2.y },
    end: { p: p2, dir: unit(ctrl, p2) },
    start: { p: p1, dir: unit(ctrl, p1) },
  };
}

/** Points of a filled arrowhead whose tip sits at `p`, pointing along `dir`. */
export function arrow({ p, dir }: { p: Pt; dir: Pt }, width: number): string {
  const len = 8 + width * 1.5;
  const half = 3.5 + width * 0.7;
  const bx = p.x - dir.x * len;
  const by = p.y - dir.y * len;
  return `${p.x},${p.y} ${bx - dir.y * half},${by + dir.x * half} ${bx + dir.y * half},${by - dir.x * half}`;
}
