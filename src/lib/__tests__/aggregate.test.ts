import { describe, expect, it } from 'vitest';
import { aggregateMaps, aggregateView, captureEdits, defaultMinCount, DEFAULT_AGGREGATE, type AggregateInfo } from '../aggregate';
import { emptyMap, makeEdge, makeNode, type ConceptMap, type Direction } from '../model';
import { decodeShared, encodeMap, findSharedCodes } from '../share';
import { removeOverlaps } from '../layout';

/** A map from propositions like ['Sun', 'heats', 'Earth', 'forward']. */
function map(props: [string, string, string, Direction?][], extra: string[] = []): ConceptMap {
  const m = emptyMap('t');
  const id = new Map<string, string>();
  const node = (label: string) => {
    if (!id.has(label)) {
      const n = makeNode(label, { x: 0, y: 0 });
      id.set(label, n.id);
      m.nodes.push({ id: n.id, position: n.position, data: n.data });
    }
    return id.get(label)!;
  };
  for (const [a, l, b, d] of props) {
    const e = makeEdge(node(a), node(b), { label: l, direction: d ?? 'forward' });
    m.edges.push({ id: e.id, source: e.source, target: e.target, data: e.data! });
  }
  extra.forEach(node);
  return m;
}

const count = (r: ReturnType<typeof aggregateMaps>, label: string) => r.nodes.find((n) => n.label === label)?.count;
const link = (r: ReturnType<typeof aggregateMaps>, a: string, b: string) => {
  const ia = r.nodes.find((n) => n.label === a)!.id;
  const ib = r.nodes.find((n) => n.label === b)!.id;
  return r.edges.find((e) => (e.source === ia && e.target === ib) || (e.source === ib && e.target === ia));
};

describe('aggregateMaps', () => {
  const maps = [
    map([['Sun', 'heats', 'Earth'], ['Earth', 'has', 'Water']]),
    map([['sun', 'warms', 'Earth'], ['Water', 'evaporates to', 'Clouds']]),
    map([['Earth', 'is heated by', 'Sun'], ['Clouds', 'bring', 'Rain']], ['Moon']),
  ];

  it('counts concepts per map, ignoring case by default', () => {
    const r = aggregateMaps(maps, DEFAULT_AGGREGATE);
    expect(count(r, 'Sun')).toBe(3);
    expect(count(r, 'Earth')).toBe(3);
    expect(count(r, 'Water')).toBe(2);
    expect(count(r, 'Moon')).toBe(1);
    expect(r.nodes).toHaveLength(6);
  });

  it('pools links by their two concepts; direction is kept only when all maps agree', () => {
    const r = aggregateMaps(maps, DEFAULT_AGGREGATE);
    const e = link(r, 'Sun', 'Earth')!;
    expect(e.count).toBe(3);
    expect(e.direction).toBe('none'); // the third map points the other way
    expect(['heats', 'warms', 'is heated by']).toContain(e.label);
    expect(e.phrases!.map((p) => p.count)).toEqual([1, 1, 1]);
    const many = aggregateMaps([map([['A', 'emit', 'B']]), map([['A', 'Emit', 'B']]), map([['A', 'produce', 'B']]), map([['A', '', 'B']])], DEFAULT_AGGREGATE);
    expect(many.edges[0].label).toBe('emit');
    expect(many.edges[0].phrases).toEqual([{ label: 'emit', count: 2 }, { label: 'produce', count: 1 }]);

    const agree = aggregateMaps([map([['Sun', 'heats', 'Earth']]), map([['Earth', 'heated by', 'Sun', 'none']]), map([['Sun', 'warms', 'Earth']])], DEFAULT_AGGREGATE);
    expect(link(agree, 'Sun', 'Earth')!.direction).toBe('none'); // one map has no direction
    const same = aggregateMaps([map([['Earth', 'orbits', 'Sun']]), map([['Earth', 'circles', 'Sun']])], DEFAULT_AGGREGATE);
    const s2 = link(same, 'Sun', 'Earth')!;
    expect(s2.direction).toBe('forward');
    expect(same.nodes.find((n) => n.id === s2.source)!.label).toBe('Earth');
  });

  it('prefers the capitalized spelling on ties', () => {
    const r = aggregateMaps([map([['agriculture', 'emits', 'methane']]), map([['Agriculture', 'emits', 'Methane']])], DEFAULT_AGGREGATE);
    expect(r.nodes.map((n) => n.label).sort()).toEqual(['Agriculture', 'Methane']);
  });

  it('can require matching linking phrases', () => {
    const r = aggregateMaps(maps, { ...DEFAULT_AGGREGATE, edgeLabels: true });
    expect(r.edges.filter((e) => e.count === 1)).toHaveLength(r.edges.length);
  });

  it('can merge labels within the allowed typos', () => {
    const typo = [map([['Photosynthesis', 'needs', 'Light']]), map([['Photosynthsis', 'needs', 'Light']])];
    expect(aggregateMaps(typo, DEFAULT_AGGREGATE).nodes).toHaveLength(3);
    expect(aggregateMaps(typo, { ...DEFAULT_AGGREGATE, matching: 'typos', typos: 1 }).nodes).toHaveLength(2);
    expect(aggregateMaps(typo, { ...DEFAULT_AGGREGATE, matching: 'typos' }).nodes.find((n) => n.label.startsWith('Photo'))!.variants).toHaveLength(1);
  });

  it('merges the groups a language model found', () => {
    const syn = [map([['Global warming', 'raises', 'Sea level']]), map([['Climate change', 'raises', 'Sea level']])];
    const r = aggregateMaps(syn, { ...DEFAULT_AGGREGATE, matching: 'llm' }, new Map([['climate change', 'global warming'], ['global warming', 'global warming']]));
    expect(r.nodes).toHaveLength(2);
    expect(link(r, r.nodes[0].label, 'Sea level')!.count).toBe(2);
    expect(r.nodes[0].variants).toEqual(['Climate change']);
  });

  it('shows links found in at least minCount maps, with their concepts', () => {
    const r = aggregateMaps(maps, DEFAULT_AGGREGATE);
    const info: AggregateInfo = { maps: maps.map(() => ({ title: 't' })), options: DEFAULT_AGGREGATE, minCount: 2, ...r };
    const view = aggregateView(info);
    expect(view.edges).toHaveLength(1); // Sun — Earth
    expect(view.nodes.map((n) => n.data.label).sort()).toEqual(['Clouds', 'Earth', 'Sun', 'Water']); // Water and Clouds are in 2 maps
    expect(view.edges[0].data.width).toBeGreaterThan(view.nodes.length > 0 ? 1.5 : 0);
  });

  describe('edits by hand', () => {
    const info = (): AggregateInfo => ({ maps: maps.map(() => ({ title: 't' })), options: DEFAULT_AGGREGATE, minCount: 2, tracked: true, ...aggregateMaps(maps, DEFAULT_AGGREGATE) });
    const labels = (v: { nodes: { data: { label: string } }[] }) => v.nodes.map((n) => n.data.label).sort();
    const at = (i: AggregateInfo, minCount: number) => aggregateView({ ...i, minCount });

    it('keep concepts and links deleted, added and changed when the threshold changes', () => {
      const i = info();
      const v = aggregateView(i);
      const sun = v.nodes.find((n) => n.data.label === 'Sun')!;
      const clouds = v.nodes.find((n) => n.data.label === 'Clouds')!;
      // Clouds deleted; Sun renamed, colored and moved; a new concept Moon linked to Earth
      const earth = v.nodes.find((n) => n.data.label === 'Earth')!;
      const moon = { id: 'n-moon', position: { x: 5, y: 5 }, data: { ...sun.data, label: 'Moon' } };
      const nodes = [
        ...v.nodes.filter((n) => n !== clouds && n !== sun),
        { ...sun, position: { x: 99, y: 77 }, data: { ...sun.data, label: 'The sun', fill: '#ffeeaa' } },
        moon,
      ];
      const edges = [...v.edges, { id: 'e-moon', source: moon.id, target: earth.id, data: { ...v.edges[0].data, label: 'orbits' } }];
      const edited = captureEdits(i, nodes, edges);

      const all = at(edited, 1);
      expect(labels(all)).not.toContain('Clouds');
      expect(labels(all)).toContain('Moon');
      const s = all.nodes.find((n) => n.id === sun.id)!;
      expect(s.data).toMatchObject({ label: 'The sun', fill: '#ffeeaa', count: sun.data.count });
      expect(s.position).toEqual({ x: 99, y: 77 });
      expect(all.edges.find((e) => e.id === 'e-moon')!.data.label).toBe('orbits');
      // concepts only shown at threshold 1 are not counted as deleted
      expect(all.nodes.length).toBe(aggregateView({ ...i, minCount: 1 }).nodes.length); // −Clouds +Moon
      // and back at the old threshold, the map is as it was edited
      expect(labels(at(edited, 2))).toEqual(labels({ nodes }));
    });

    it('hiding a concept by the threshold is no deletion', () => {
      const i = { ...info(), minCount: 1 };
      const v = aggregateView(i);
      const at3 = captureEdits({ ...i }, v.nodes, v.edges);
      const fewer = at({ ...at3 }, 3);
      const back = at(captureEdits({ ...at3, minCount: 3 }, fewer.nodes, fewer.edges), 1);
      expect(labels(back)).toEqual(labels(v));
    });

    it('a concept deleted by hand comes back when it is there again (undo)', () => {
      const i = info();
      const v = aggregateView(i);
      const without = captureEdits(i, v.nodes.slice(1), v.edges.filter((e) => e.source !== v.nodes[0].id && e.target !== v.nodes[0].id));
      expect(without.removed).toContain(v.nodes[0].id);
      const undone = captureEdits(without, v.nodes, v.edges);
      expect(undone.removed ?? []).not.toContain(v.nodes[0].id);
      expect(labels(aggregateView(undone))).toEqual(labels(v));
    });

    it('maps aggregated earlier: concepts and links missing are not taken as deleted', () => {
      // An older map whose threshold (1) did not match what it showed (threshold 2).
      const i = { ...info(), tracked: undefined, minCount: 1 };
      const v = at(i, 2);
      const c = captureEdits(i, v.nodes, v.edges);
      expect(c.removed).toBeUndefined();
      expect(c.tracked).toBe(true);
      expect(at(c, 1).edges.length).toBe(at(i, 1).edges.length);
      // and deletions recorded earlier without tracking are ignored
      expect(aggregateView({ ...i, removed: [v.edges[0].id] }).edges.length).toBe(at(i, 1).edges.length);
    });

    it('a view without edits records none', () => {
      const i = info();
      const v = aggregateView(i);
      const c = captureEdits(i, v.nodes, v.edges);
      expect(c.removed).toBeUndefined();
      expect(c.added).toBeUndefined();
      expect([...c.nodes, ...c.edges].some((x) => x.edits)).toBe(false);
      expect(aggregateView(c)).toEqual(v);
    });
  });

  it('defaults to all links when there are few', () => {
    expect(defaultMinCount(aggregateMaps(maps, DEFAULT_AGGREGATE).edges, 3)).toBe(1);
  });
});

describe('sharing maps as links', () => {
  it('round-trips a map through a code and a full link', async () => {
    const m = maps0();
    const code = await encodeMap(m, 'Lea');
    expect(code).toMatch(/^[A-Za-z0-9_-]+$/);
    expect((await decodeShared(code)).map.nodes).toHaveLength(m.nodes.length);
    const shared = await decodeShared(`https://example.org/ConceptMappR/#map=${code}`);
    expect(shared.from).toBe('Lea');
    expect(shared.map.title).toBe(m.title);
  });

  it('finds all links in a pasted text', async () => {
    const a = await encodeMap(maps0(), 'Mia');
    const b = await encodeMap(map([['Moon', 'orbits', 'Earth']]), 'Noah');
    const text = `Hi, here is my map: https://x.org/ConceptMappR/#map=${a}\n\nMia\n> https://x.org/ConceptMappR/#map=${b}. Thanks! (again: https://x.org/#map=${a})`;
    const codes = findSharedCodes(text);
    expect(codes).toEqual([a, b]);
    expect((await decodeShared(codes[1])).from).toBe('Noah');
  });

  it('rejects text that is not a shared map', async () => {
    await expect(decodeShared('hello')).rejects.toThrow();
  });
});

function maps0() {
  return map([['Sun', 'heats', 'Earth']]);
}

describe('removeOverlaps', () => {
  it('pushes stacked boxes apart until none overlap', () => {
    const nodes = Array.from({ length: 12 }, (_, i) => ({ id: `n${i}`, w: 150, h: 44 }));
    const pos = new Map(nodes.map((n, i) => [n.id, { x: (i % 3) * 20, y: (i % 4) * 10 }]));
    removeOverlaps(nodes, pos);
    for (const a of nodes)
      for (const b of nodes) {
        if (a === b) continue;
        const pa = pos.get(a.id)!;
        const pb = pos.get(b.id)!;
        const overlap = pa.x < pb.x + b.w && pb.x < pa.x + a.w && pa.y < pb.y + b.h && pb.y < pa.y + a.h;
        expect(overlap).toBe(false);
      }
  });
});

describe('typo matching in comparisons', () => {
  it('matches a misspelt concept even when the map also has the correct spelling', async () => {
    const { compareMaps, DEFAULT_COMPARE } = await import('../analysis');
    const { parseTable } = await import('../io');
    const own = parseTable('Allpha\tcases\tBeta\t1\nAlpha\texplains\tGamma\t0\nBeta\tneeds\tGamma\t1\n', 'own');
    const ref = parseTable('Alpha\tcauses\tBeta\t1\nAlpha\texplains\tGamma\t0\nBeta\tneeds\tGamma\t1\n', 'ref');
    const id = (m: typeof own, l: string) => m.nodes.find((n) => n.data.label === l)!.id;
    const exact = compareMaps(own, ref, DEFAULT_COMPARE);
    expect(exact.nodeStatus[id(own, 'Allpha')]).toBe('extra');
    const typos = compareMaps(own, ref, { ...DEFAULT_COMPARE, matching: 'typos', distance: 1 });
    expect(typos.matchedTo[id(own, 'Allpha')]).toBe(id(ref, 'Alpha'));
    expect(typos.matchKind[id(own, 'Allpha')]).toBe('typo');
    expect(typos.edgeRecall).toBe(1); // "Allpha cases Beta" now counts as "Alpha causes Beta"
    expect(typos.nodePrecision).toBe(1);
  });

  it('marks links whose linking phrase only matches within the allowed typos', async () => {
    const { compareMaps, DEFAULT_COMPARE } = await import('../analysis');
    const { parseTable } = await import('../io');
    const own = parseTable('Alpha\texplans\tGamma\t0\nBeta\tneeds\tGamma\t1\n', 'own');
    const ref = parseTable('Alpha\texplains\tGamma\t0\nBeta\tneeds\tGamma\t1\n', 'ref');
    const e = (m: typeof own, l: string) => m.edges.find((x) => x.data.label === l)!.id;
    const strict = compareMaps(own, ref, { ...DEFAULT_COMPARE, edgeLabels: true });
    expect(strict.edgeStatus[e(own, 'explans')]).toBe('extra');
    const typos = compareMaps(own, ref, { ...DEFAULT_COMPARE, edgeLabels: true, matching: 'typos', distance: 1 });
    expect(typos.edgeStatus[e(own, 'explans')]).toBe('shared');
    expect(typos.edgeKind[e(own, 'explans')]).toBe('typo');
    expect(typos.edgeMatchedTo[e(own, 'explans')]).toBe(e(ref, 'explains'));
    expect(typos.edgeKind[e(own, 'needs')]).toBe('concepts');
  });
});
