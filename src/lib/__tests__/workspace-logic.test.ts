// The logic behind suggestions, replays, duplicates and the Compare colors
// (the plain modules the workspace uses).
import { describe, expect, it } from 'vitest';
import { compareMaps, DEFAULT_COMPARE } from '../analysis';
import { parseTable } from '../io';
import { fromMap, makeEdge, makeNode, type ConceptNode } from '../model';
import { acceptGhostIn, isDismissedRef, missingEdgeId, missingGhosts, missingNodeId, resolveSuggestions, withGhosts, type GhostNode } from '../ghosts';
import { diffCounts, framesBounds, replayFrame, replaySegment } from '../replay';
import { duplicateGroups, mergeInto, twinOf } from '../duplicates';
import { comparisonLinkColors } from '../overlays';

/** My map and a reference: the reference also has Rain (linked to Clouds) and Sea (linked to Rain). */
function setup() {
  const own = parseTable('Sun\theats\tWater\t1\nWater\tforms\tClouds\t1\n', 'own');
  const ref = parseTable('Sun\theats\tWater\t1\nWater\tforms\tClouds\t1\nClouds\tbring\tRain\t1\nRain\tfills\tSea\t1\n', 'ref');
  const cmp = compareMaps(own, ref, DEFAULT_COMPARE);
  const refId = (l: string) => ref.nodes.find((n) => n.data.label === l)!.id;
  const refEdge = (l: string) => ref.edges.find((e) => e.data.label === l)!.id;
  return { own, ref, cmp, refId, refEdge, concepts: fromMap(own).nodes };
}

describe('suggestions for what the map is missing', () => {
  it('suggests missing concepts and links, chained onto each other', () => {
    const { ref, cmp, concepts, refId, refEdge } = setup();
    const g = missingGhosts(cmp, ref, concepts, new Map(), new Set());
    expect(g.nodes.map((n) => n.data.label).sort()).toEqual(['Rain', 'Sea']);
    expect(g.edges.map((e) => e.id).sort()).toEqual([missingEdgeId(refEdge('bring')), missingEdgeId(refEdge('fills'))].sort());
    // Rain hangs on the own Clouds, Sea on the suggested Rain.
    const clouds = concepts.find((n) => n.data.label === 'Clouds')!.id;
    const bring = g.edges.find((e) => e.id === missingEdgeId(refEdge('bring')))!;
    expect([bring.source, bring.target]).toEqual([clouds, missingNodeId(refId('Rain'))]);
  });

  it('places suggestions where nothing else is', () => {
    const { ref, cmp, concepts: own } = setup();
    const concepts = own.map((n, i) => ({ ...n, position: { x: i * 220, y: 0 } }));
    const g = missingGhosts(cmp, ref, concepts, new Map(), new Set());
    const ghosts = g.nodes.map((n) => n.position);
    const apart = (a: { x: number; y: number }, b: { x: number; y: number }) => Math.abs(a.x - b.x) > 100 || Math.abs(a.y - b.y) > 40;
    for (const [i, a] of ghosts.entries()) {
      for (const c of concepts) expect(apart(a, c.position)).toBe(true);
      for (const b of ghosts.slice(i + 1)) expect(apart(a, b)).toBe(true);
    }
  });

  it('keeps the position of suggestions already shown', () => {
    const { ref, cmp, concepts, refId } = setup();
    const at = { x: 999, y: 777 };
    const g = missingGhosts(cmp, ref, concepts, new Map([[missingNodeId(refId('Rain')), at]]), new Set());
    expect(g.nodes.find((n) => n.data.label === 'Rain')!.position).toEqual(at);
  });

  it('leaves out dismissed suggestions and the links that need them', () => {
    const { ref, cmp, concepts, refId, refEdge } = setup();
    const dismissed = new Set([missingNodeId(refId('Rain'))]);
    const g = missingGhosts(cmp, ref, concepts, new Map(), dismissed);
    expect(g.nodes.map((n) => n.data.label)).toEqual(['Sea']);
    expect(g.edges).toHaveLength(0);
    // In the list, both links count as dismissed with Rain.
    expect(isDismissedRef('node', refId('Rain'), dismissed, ref, cmp.missingNodes)).toBe(true);
    expect(isDismissedRef('edge', refEdge('bring'), dismissed, ref, cmp.missingNodes)).toBe(true);
    expect(isDismissedRef('edge', refEdge('fills'), dismissed, ref, cmp.missingNodes)).toBe(true);
    expect(isDismissedRef('node', refId('Sea'), dismissed, ref, cmp.missingNodes)).toBe(false);
  });

  it('accepting a link also accepts the suggested concept it connects, and records both', () => {
    const { ref, cmp, concepts, refEdge } = setup();
    const g = missingGhosts(cmp, ref, concepts, new Map(), new Set());
    const shown = withGhosts(concepts, fromMap(setup().own).edges, 'compare', g.nodes, g.edges);
    const r = acceptGhostIn(shown.nodes, shown.edges, missingEdgeId(refEdge('bring')));
    const rain = r.nodes.find((n) => n.type === 'concept' && n.data.label === 'Rain');
    expect(rain).toBeDefined();
    expect(r.nodes.some((n) => n.type === 'ghost' && n.data.label === 'Rain')).toBe(false);
    // The suggested link from Rain to Sea now starts at the real Rain.
    const fills = r.edges.find((e) => e.id === missingEdgeId(refEdge('fills')))!;
    expect(fills.source === rain!.id || fills.target === rain!.id).toBe(true);
    expect([...r.created.values()].sort()).toEqual([missingEdgeId(refEdge('bring')), g.nodes.find((n) => n.data.label === 'Rain')!.id].sort());
  });

  it('replacing the suggestions of one origin keeps the others and drops links to removed ones', () => {
    const a = makeNode('A', { x: 0, y: 0 });
    const ghost: GhostNode = { id: 'ghost-c-x', type: 'ghost', position: { x: 0, y: 0 }, data: { label: 'X', origin: 'compare' } };
    const other: GhostNode = { id: 'ghost-a-y', type: 'ghost', position: { x: 0, y: 0 }, data: { label: 'Y', origin: 'assistant' } };
    const edges = [{ id: 'ghost-ae-1', type: 'ghostLink' as const, source: a.id, target: ghost.id, data: { label: '', origin: 'assistant' as const } }];
    const r = withGhosts([a, ghost, other], edges, 'compare', [], []);
    expect(r.nodes.map((n) => n.id)).toEqual([a.id, other.id]);
    expect(r.edges).toHaveLength(0);
  });
});

describe('assistant suggestions', () => {
  it('anchors new concepts on the concept they name, also by part of its label', () => {
    const sun = makeNode('The Sun', { x: 0, y: 0 });
    const r = resolveSuggestions(
      [
        { type: 'add_concept', label: 'Light', connect_to: 'sun', linking_phrase: 'emits', rationale: '' },
        { type: 'relabel', target: 'The Sun', new_label: 'Sun', rationale: '' },
      ],
      [sun],
      [],
    );
    expect(r.nodes).toHaveLength(1);
    expect(r.edges[0]).toMatchObject({ source: sun.id, target: r.nodes[0].id, data: { label: 'emits' } });
    expect(r.relabels[sun.id].label).toBe('Sun');
  });
});

describe('replay', () => {
  const a = makeNode('A', { x: 0, y: 0 });
  const b = makeNode('B', { x: 200, y: 0 });
  const c = makeNode('C', { x: 0, y: 200 });
  const from = { nodes: [a, b], edges: [makeEdge(a.id, b.id, { label: 'to' })] };
  const to = { nodes: [{ ...a, position: { x: 100, y: 100 } }, { ...b, data: { ...b.data, label: 'Bee' } }, c], edges: [] };

  it('counts what changed between two steps', () => {
    expect(diffCounts(from, to)).toEqual({ added: 1, removed: 0, changed: 1, moved: 1, links: 1 });
  });

  it('moves concepts in between, and fades removed and new elements', () => {
    const start = replayFrame(from, to, 0);
    const mid = replayFrame(from, to, 0.5);
    const end = replayFrame(from, to, 1);
    const pos = (f: typeof start) => f.nodes.find((n) => n.id === a.id)!.position;
    expect(pos(start)).toEqual({ x: 0, y: 0 });
    expect(pos(mid).x).toBeGreaterThan(0);
    expect(pos(mid).x).toBeLessThan(100);
    expect(pos(end)).toEqual({ x: 100, y: 100 });
    expect(start.fade[c.id]).toEqual({ alpha: 0, kind: 'added' });
    expect(end.fade[c.id]).toEqual({ alpha: 1, kind: 'added' });
    expect(end.fade[from.edges[0].id]).toEqual({ alpha: 0, kind: 'removed' });
    expect(end.fade[b.id].kind).toBe('changed');
  });

  it('splits the whole replay into steps', () => {
    expect(replaySegment(0, 3)).toEqual({ seg: 0, local: 0, n: 2 });
    expect(replaySegment(0.75, 3)).toEqual({ seg: 1, local: 0.5, n: 2 });
    expect(replaySegment(1, 3)).toEqual({ seg: 1, local: 1, n: 2 });
  });

  it('fits all steps', () => {
    expect(framesBounds([from, to])).toEqual({ x: 0, y: 0, width: 350, height: 244 });
    expect(framesBounds([])).toBeNull();
  });
});

describe('duplicate concepts', () => {
  const n = (label: string) => makeNode(label, { x: 0, y: 0 });

  it('finds labels that occur more than once (spaces and case ignored)', () => {
    const [a, b, c, d] = [n('Sea level'), n('sea  level'), n('Ice'), n('')];
    const e = n('');
    expect(duplicateGroups([a, b, c, d, e])).toEqual([{ label: 'Sea level', ids: [a.id, b.id] }]);
    expect(twinOf([a, b, c], c.id, 'SEA LEVEL')?.id).toBe(a.id);
    expect(twinOf([a, b, c], c.id, 'Ocean')).toBeNull();
  });

  it('merging moves the links over and drops self-links and duplicate links', () => {
    const [keep, drop, x]: ConceptNode[] = [n('Ice'), n('ice'), n('Sea')];
    const edges = [
      makeEdge(keep.id, x.id, { label: 'melts into' }),
      makeEdge(drop.id, x.id, { label: 'Melts  into' }),
      makeEdge(drop.id, keep.id, { label: 'is' }),
      makeEdge(drop.id, x.id, { label: 'raises' }),
    ];
    const r = mergeInto([keep, drop, x], edges, [[keep.id, drop.id]]);
    expect(r.nodes.map((m) => m.id)).toEqual([keep.id, x.id]);
    expect(r.edges.map((e) => [e.source, e.target, e.data!.label])).toEqual([
      [keep.id, x.id, 'melts into'],
      [keep.id, x.id, 'raises'],
    ]);
  });
});

describe('Compare colors', () => {
  it('colors links green when the same, blue when similar, orange when only in my map', () => {
    const own = parseTable('Alpha\tcauses\tBeta\t1\nAllpha\texplains\tGamma\t1\nBeta\tneeds\tDelta\t1\n', 'own');
    const ref = parseTable('Alpha\tcauses\tBeta\t1\nAlpha\texplains\tGamma\t1\n', 'ref');
    const cmp = compareMaps(own, ref, { ...DEFAULT_COMPARE, matching: 'typos', distance: 1 });
    const colors = comparisonLinkColors(cmp, fromMap(own).edges);
    const color = (label: string) => colors[own.edges.find((e) => e.data.label === label)!.id].color;
    expect(color('causes')).toBe('var(--ok)');
    expect(color('explains')).toBe('var(--fuzzy)');
    expect(color('needs')).toBe('var(--extra)');
  });
});
