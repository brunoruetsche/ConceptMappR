// Replay of how a map changed: the frames between two steps (saved versions
// or the current map) and what changed from one step to the next. Pure
// functions; the workspace (state.svelte.ts) animates t and shows the frames.

import { fromMap, type ConceptNode, type LinkEdge } from './model';

export type ReplayKind = 'added' | 'removed' | 'changed' | 'same';
/** A step of a replay: a saved version (its time) or the current map. */
export type ReplayKey = number | 'now';
export type Frame = ReturnType<typeof fromMap>;
export type ReplayCounts = { added: number; removed: number; changed: number; moved: number; links: number };
export type ReplayFade = Record<string, { alpha: number; kind: ReplayKind }>;

const clamp01 = (x: number) => Math.min(1, Math.max(0, x));
const ease = (x: number) => (x < 0.5 ? 2 * x * x : 1 - (-2 * x + 2) ** 2 / 2);
/** Progress of one phase of the replay, which runs from a to b of the whole. */
const phase = (t: number, a: number, b: number) => ease(clamp01((t - a) / (b - a)));
const lerp = (a: number, b: number, t: number) => a + (b - a) * t;
export const sameData = (a: unknown, b: unknown) => JSON.stringify(a) === JSON.stringify(b);

/** What changed from one step of a replay to the next. */
export function diffCounts(from: Frame, to: Frame): ReplayCounts {
  const fromN = new Map(from.nodes.map((n) => [n.id, n]));
  const toIds = new Set(to.nodes.map((n) => n.id));
  const fromE = new Map(from.edges.map((e) => [e.id, e]));
  const toE = new Set(to.edges.map((e) => e.id));
  const c: ReplayCounts = { added: 0, removed: 0, changed: 0, moved: 0, links: 0 };
  for (const n of to.nodes) {
    const a = fromN.get(n.id);
    if (!a) c.added++;
    else {
      if (!sameData(a.data, n.data)) c.changed++;
      if (Math.hypot(a.position.x - n.position.x, a.position.y - n.position.y) > 2) c.moved++;
    }
  }
  c.removed = from.nodes.filter((n) => !toIds.has(n.id)).length;
  c.links =
    to.edges.filter((e) => !fromE.has(e.id) || !sameData(fromE.get(e.id)!.data, e.data)).length +
    from.edges.filter((e) => !toE.has(e.id)).length;
  return c;
}

/** Index of the step pair shown at t (0–1 over all steps), and the progress within it. */
export function replaySegment(t: number, steps: number) {
  const n = Math.max(1, steps - 1);
  const seg = Math.max(0, Math.min(n - 1, Math.floor(t * n)));
  return { seg, local: t * n - seg, n };
}

/**
 * One frame between two steps, at local progress 0–1: removed elements fade
 * out first, then concepts move and change, then new elements fade in.
 */
export function replayFrame(from: Frame, to: Frame, local: number): { nodes: ConceptNode[]; edges: LinkEdge[]; fade: ReplayFade } {
  const out = 1 - phase(local, 0, 0.3);
  const move = phase(local, 0.2, 0.8);
  const fadeIn = phase(local, 0.7, 1);
  const late = local >= 0.5;
  const fade: ReplayFade = {};
  const toN = new Map(to.nodes.map((n) => [n.id, n]));
  const fromN = new Set(from.nodes.map((n) => n.id));
  const nodes: ConceptNode[] = [];
  for (const a of from.nodes) {
    const b = toN.get(a.id);
    if (!b) {
      nodes.push({ ...a, selected: false });
      fade[a.id] = { alpha: out, kind: 'removed' };
      continue;
    }
    const size = (k: 'width' | 'height') => (a[k] && b[k] ? lerp(a[k], b[k], move) : late ? b[k] : a[k]);
    const w = size('width');
    const h = size('height');
    nodes.push({
      ...(late ? b : a),
      ...(w ? { width: w } : {}),
      ...(h ? { height: h } : {}),
      position: { x: lerp(a.position.x, b.position.x, move), y: lerp(a.position.y, b.position.y, move) },
      selected: false,
    });
    fade[a.id] = { alpha: 1, kind: sameData(a.data, b.data) ? 'same' : 'changed' };
  }
  for (const b of to.nodes) {
    if (fromN.has(b.id)) continue;
    nodes.push({ ...b, selected: false });
    fade[b.id] = { alpha: fadeIn, kind: 'added' };
  }
  const toE = new Map(to.edges.map((e) => [e.id, e]));
  const fromE = new Set(from.edges.map((e) => e.id));
  const edges: LinkEdge[] = [];
  for (const a of from.edges) {
    const b = toE.get(a.id);
    if (!b) {
      edges.push({ ...a, selected: false });
      fade[a.id] = { alpha: out, kind: 'removed' };
    } else {
      edges.push({ ...(late ? b : a), selected: false });
      fade[a.id] = { alpha: 1, kind: sameData(a.data, b.data) ? 'same' : 'changed' };
    }
  }
  for (const b of to.edges) {
    if (fromE.has(b.id)) continue;
    edges.push({ ...b, selected: false });
    fade[b.id] = { alpha: fadeIn, kind: 'added' };
  }
  return { nodes, edges, fade };
}

/** The area all steps cover, so the view can fit them and nothing moves out of sight. */
export function framesBounds(frames: Frame[]): { x: number; y: number; width: number; height: number } | null {
  let x0 = Infinity, y0 = Infinity, x1 = -Infinity, y1 = -Infinity;
  for (const f of frames)
    for (const n of f.nodes) {
      x0 = Math.min(x0, n.position.x);
      y0 = Math.min(y0, n.position.y);
      x1 = Math.max(x1, n.position.x + (n.width ?? 150));
      y1 = Math.max(y1, n.position.y + (n.height ?? 44));
    }
  return isFinite(x0) ? { x: x0, y: y0, width: x1 - x0, height: y1 - y0 } : null;
}
