import { readFileSync } from 'node:fs';
import { describe, expect, it } from 'vitest';
import { compareMaps, DEFAULT_COMPARE, typoDistance, mapMeasures } from '../analysis';
import { parseTable, toCsv } from '../io';

const learner = parseTable(readFileSync(new URL('../samples/learner.tsv', import.meta.url), 'utf8'), 'learner');
const expert = parseTable(readFileSync(new URL('../samples/expert.tsv', import.meta.url), 'utf8'), 'expert');
const idOf = (label: string) => learner.nodes.find((n) => n.data.label === label)!.id;

// Reference values computed with igraph (as used by the original R app).
describe('network measures match igraph', () => {
  const m = mapMeasures(learner);
  it('global measures', () => {
    expect(m.nodes).toBe(20);
    expect(m.edges).toBe(25);
    expect(m.density).toBeCloseTo(0.1316, 4);
    expect(m.diameter).toBe(8);
    expect(m.meanDistance).toBeCloseTo(3.6579, 4);
  });
  it.each([
    ['Global Warming', 6, 50, 0.3393],
    ['Climate Change', 5, 115.5, 0.4318],
    ['Climate Refugees', 4, 94, 0.4043],
    ['Ecosystems', 3, 48, 0.2754],
    ['River straigthening', 1, 0, 0.2346],
  ])('%s', (label, degree, betweenness, closeness) => {
    const id = idOf(label);
    expect(m.degree[id]).toBe(degree);
    expect(m.betweenness[id]).toBeCloseTo(betweenness, 4);
    expect(m.closeness[id]).toBeCloseTo(closeness, 4);
  });
  it('isolated concepts get zero', () => {
    const m2 = mapMeasures({ nodes: [...learner.nodes, { id: 'x', position: { x: 0, y: 0 }, data: { ...learner.nodes[0].data, label: 'Lonely' } }], edges: learner.edges });
    expect(m2.isolates).toBe(1);
    expect(m2.closeness.x).toBe(0);
  });
});

describe('comparison', () => {
  it('finds concepts and propositions missing from the learner map', () => {
    const r = compareMaps(learner, expert, DEFAULT_COMPARE);
    const label = (id: string) => expert.nodes.find((n) => n.id === id)!.data.label;
    expect(r.missingNodes.map(label).sort()).toEqual(['Coastal Flooding', 'Rising Sea Levels']);
    expect(r.missingEdges).toHaveLength(4);
    expect(r.nodeRecall).toBeCloseTo(20 / 22, 4);
  });
  it('typo matching, with and without case sensitivity', () => {
    const typo = parseTable('climate chnage\tleads to\tGlobal Warming\n', 't');
    const id = typo.nodes[0].id;
    const status = (o: Partial<typeof DEFAULT_COMPARE>) => compareMaps(typo, expert, { ...DEFAULT_COMPARE, ...o }).nodeStatus[id];
    expect(status({ matching: 'exact' })).toBe('extra');
    expect(status({ matching: 'typos', distance: 1 })).toBe('shared'); // swapped letters = 1 typo
    expect(status({ matching: 'typos', distance: 1, ignoreCase: false })).toBe('extra'); // + 2 case differences
    expect(status({ matching: 'typos', distance: 3, ignoreCase: false })).toBe('shared');
  });
  it('typos in linking phrases', () => {
    const own = parseTable('Climate Change\tlead to\tGlobal Warming\n', 't');
    const opt = { ...DEFAULT_COMPARE, edgeLabels: true };
    expect(compareMaps(own, expert, opt).edgeStatus[own.edges[0].id]).toBe('extra');
    expect(compareMaps(own, expert, { ...opt, matching: 'typos', distance: 1 }).edgeStatus[own.edges[0].id]).toBe('shared');
  });
  it('uses LLM matches only in LLM mode', () => {
    const own = parseTable('Global heating\tcauses\tIce melting\n', 't');
    const ref = (l: string) => expert.nodes.find((n) => n.data.label === l)!.id;
    const llm = {
      concepts: { [own.nodes[0].id]: ref('Global Warming'), [own.nodes[1].id]: ref('Melting Ice Caps') },
      propositions: {},
    };
    expect(compareMaps(own, expert, DEFAULT_COMPARE, llm).nodeStatus[own.nodes[0].id]).toBe('extra');
    const r = compareMaps(own, expert, { ...DEFAULT_COMPARE, matching: 'llm' }, llm);
    expect(r.matchKind[own.nodes[0].id]).toBe('llm');
    expect(r.edgeStatus[own.edges[0].id]).toBe('shared'); // Global Warming —causes→ Melting Ice Caps
  });
  it('LLM pairs cannot take reference elements that are already matched', () => {
    const own = parseTable('Global Warming\tcauses\tMelting Ice Caps\nWarmth\tcauses\tIce\n', 't');
    const id = (m: typeof own, l: string) => m.nodes.find((n) => n.data.label === l)!.id;
    const llm = {
      concepts: { [id(own, 'Warmth')]: id(expert, 'Global Warming'), [id(own, 'Ice')]: id(expert, 'Rising Sea Levels') },
      propositions: { [own.edges[1].id]: expert.edges.find((e) => e.data.label === 'causes' && e.source === id(expert, 'Global Warming'))!.id },
    };
    const r = compareMaps(own, expert, { ...DEFAULT_COMPARE, matching: 'llm' }, llm);
    expect(r.nodeStatus[id(own, 'Warmth')]).toBe('extra'); // Global Warming already matched exactly
    expect(r.matchKind[id(own, 'Ice')]).toBe('llm');
    expect(r.edgeKind[own.edges[0].id]).toBe('concepts');
    expect(r.edgeStatus[own.edges[1].id]).toBe('extra'); // that reference link is already taken
  });
  it('typo distance', () => {
    expect(typoDistance('kitten', 'sitting')).toBe(3);
    expect(typoDistance('warmnig', 'warming')).toBe(1);
  });
});

describe('import / export', () => {
  it('reads arrowheads and round-trips CSV', () => {
    const m = parseTable('A,E1,B,0\nB,E2,C,1\nA,E3,C,2\nD\n', 't');
    expect(m.edges.map((e) => e.data.direction)).toEqual(['none', 'forward', 'both']);
    expect(m.nodes).toHaveLength(4);
    expect(toCsv(m)).toBe('A,E1,B,0\nB,E2,C,1\nA,E3,C,2\nD\n');
  });
});
