import type { ConceptMap } from './model';
import { nodeText } from './model';

// ---------------------------------------------------------------------------
// Network measures — port of computeNetworkMeasures() in functions.R.
// As in the R version the graph is treated as undirected (multi-edges kept,
// self-loops ignored for distances), measures for isolated nodes are 0.
// ---------------------------------------------------------------------------

export type Measures = {
  nodes: number; // connected nodes (degree > 0)
  isolates: number;
  edges: number;
  density: number;
  diameter: number;
  meanDistance: number;
  degree: Record<string, number>;
  betweenness: Record<string, number>;
  closeness: Record<string, number>;
};

export type CentralityKey = 'degree' | 'betweenness' | 'closeness';

type MiniGraph = { ids: string[]; edges: { source: string; target: string }[] };

export function computeMeasures({ ids, edges }: MiniGraph): Measures {
  const n = ids.length;
  const adj = new Map<string, string[]>(ids.map((id) => [id, []]));
  const degree: Record<string, number> = Object.fromEntries(ids.map((id) => [id, 0]));
  let m = 0;
  for (const e of edges) {
    if (!adj.has(e.source) || !adj.has(e.target)) continue;
    m++;
    degree[e.source]++;
    degree[e.target]++; // a self-loop counts twice, like igraph
    if (e.source !== e.target) {
      adj.get(e.source)!.push(e.target);
      adj.get(e.target)!.push(e.source);
    }
  }

  // Brandes' algorithm; BFS from each node also yields distances.
  const betweenness: Record<string, number> = Object.fromEntries(ids.map((id) => [id, 0]));
  const closeness: Record<string, number> = {};
  let diameter = 0;
  let distSum = 0;
  let distPairs = 0;

  for (const s of ids) {
    const stack: string[] = [];
    const pred = new Map<string, string[]>(ids.map((id) => [id, []]));
    const sigma = new Map<string, number>(ids.map((id) => [id, 0]));
    const dist = new Map<string, number>();
    sigma.set(s, 1);
    dist.set(s, 0);
    const queue = [s];
    for (let qi = 0; qi < queue.length; qi++) {
      const v = queue[qi];
      stack.push(v);
      for (const w of adj.get(v)!) {
        if (!dist.has(w)) {
          dist.set(w, dist.get(v)! + 1);
          queue.push(w);
        }
        if (dist.get(w) === dist.get(v)! + 1) {
          sigma.set(w, sigma.get(w)! + sigma.get(v)!);
          pred.get(w)!.push(v);
        }
      }
    }
    const delta = new Map<string, number>(ids.map((id) => [id, 0]));
    while (stack.length) {
      const w = stack.pop()!;
      for (const v of pred.get(w)!) {
        delta.set(v, delta.get(v)! + (sigma.get(v)! / sigma.get(w)!) * (1 + delta.get(w)!));
      }
      if (w !== s) betweenness[w] += delta.get(w)!;
    }
    // Closeness over reachable nodes (igraph, normalized = 1 / mean distance)
    let reach = 0;
    let sum = 0;
    for (const [id, d] of dist) {
      if (id === s) continue;
      reach++;
      sum += d;
      diameter = Math.max(diameter, d);
    }
    closeness[s] = reach > 0 ? reach / sum : 0;
    distSum += sum;
    distPairs += reach;
  }
  for (const id of ids) betweenness[id] /= 2; // undirected: each pair counted twice

  const isolates = ids.filter((id) => degree[id] === 0).length;
  return {
    nodes: n - isolates,
    isolates,
    edges: m,
    density: n > 1 ? m / ((n * (n - 1)) / 2) : 0,
    diameter,
    meanDistance: distPairs ? distSum / distPairs : 0,
    degree,
    betweenness,
    closeness,
  };
}

export const mapMeasures = (map: Pick<ConceptMap, 'nodes' | 'edges'>) =>
  computeMeasures({ ids: map.nodes.map((n) => n.id), edges: map.edges });

// ---------------------------------------------------------------------------
// Comparison with a reference map — extends prepareDataMatched(),
// caseInsensitiveMatch() and approximateMatch() in functions.R.
// ---------------------------------------------------------------------------

export type MatchingType = 'exact' | 'typos' | 'llm';
export type CompareOptions = {
  matching: MatchingType;
  ignoreCase: boolean;
  distance: number; // allowed typos for 'typos' (concepts and linking phrases)
  edgeLabels: boolean; // must linking phrases match?
  direction: boolean; // must direction match?
};

export const DEFAULT_COMPARE: CompareOptions = {
  matching: 'exact',
  ignoreCase: true,
  distance: 1,
  edgeLabels: false,
  direction: false,
};

/** Matches proposed by the LLM: own id -> reference id. */
export type LlmMatches = {
  concepts: Record<string, string>;
  propositions: Record<string, string>;
};

export type ComparisonResult = {
  nodeStatus: Record<string, 'shared' | 'extra'>; // keyed by own node id
  edgeStatus: Record<string, 'shared' | 'extra'>; // keyed by own edge id
  matchedTo: Record<string, string>; // own node id -> reference node id
  matchKind: Record<string, 'exact' | 'typo' | 'llm'>; // how each own node was matched
  edgeKind: Record<string, 'concepts' | 'typo' | 'llm'>; // how each shared own edge was matched ('typo': linking phrase only within the allowed typos)
  edgeMatchedTo: Record<string, string>; // own edge id -> reference edge id
  missingNodes: string[]; // reference node ids
  missingEdges: string[]; // reference edge ids
  nodeRecall: number; // share of reference concepts present
  edgeRecall: number; // share of reference propositions present
  nodePrecision: number;
  edgePrecision: number;
};

/**
 * Number of typos between two strings: insertions, deletions, substitutions
 * and swaps of neighbouring letters each count as one (optimal string
 * alignment distance), so "Warmnig" is one typo away from "Warming".
 */
export function typoDistance(a: string, b: string): number {
  if (a === b) return 0;
  const d: number[][] = Array.from({ length: a.length + 1 }, (_, i) => [i, ...Array(b.length).fill(0)]);
  for (let j = 1; j <= b.length; j++) d[0][j] = j;
  for (let i = 1; i <= a.length; i++) {
    for (let j = 1; j <= b.length; j++) {
      const cost = a[i - 1] === b[j - 1] ? 0 : 1;
      d[i][j] = Math.min(d[i - 1][j] + 1, d[i][j - 1] + 1, d[i - 1][j - 1] + cost);
      if (i > 1 && j > 1 && a[i - 1] === b[j - 2] && a[i - 2] === b[j - 1]) d[i][j] = Math.min(d[i][j], d[i - 2][j - 2] + 1);
    }
  }
  return d[a.length][b.length];
}

type Mini = Pick<ConceptMap, 'nodes' | 'edges'>;

export function compareMaps(own: Mini, ref: Mini, opt: CompareOptions, llm?: LlmMatches | null): ComparisonResult {
  const norm = (s: string) => {
    const t = s.replace(/\s+/g, ' ').trim();
    return opt.ignoreCase ? t.toLowerCase() : t;
  };
  const typos = opt.matching === 'typos' ? opt.distance : 0;
  const same = (a: string, b: string) => {
    const x = norm(a);
    const y = norm(b);
    return x === y || (typos > 0 && typoDistance(x, y) <= typos);
  };

  // --- Concepts: exact first, then nearest within the allowed typos, then LLM.
  const refByKey = new Map<string, string>();
  for (const n of ref.nodes) {
    const k = norm(nodeText(n.data));
    if (!refByKey.has(k)) refByKey.set(k, n.id);
  }
  const refIds = new Set(ref.nodes.map((n) => n.id));
  const matchedTo: Record<string, string> = {};
  const matchKind: ComparisonResult['matchKind'] = {};
  const usedRef = new Set<string>();
  const assign = (own: string, r: string, kind: 'exact' | 'typo' | 'llm') => {
    matchedTo[own] = r;
    matchKind[own] = kind;
    usedRef.add(r);
  };
  // 1. identical labels
  const unmatched: { id: string; key: string }[] = [];
  for (const n of own.nodes) {
    const key = norm(nodeText(n.data));
    const hit = refByKey.get(key);
    if (hit) assign(n.id, hit, 'exact');
    else unmatched.push({ id: n.id, key });
  }
  // 2. nearest label within the allowed typos. As in the original app, a
  //    reference concept may be matched more than once: "Allpha" still matches
  //    "Alpha" when the map also contains "Alpha" itself.
  if (typos > 0) {
    for (const { id, key } of unmatched) {
      let best: string | undefined;
      let bestD = Infinity;
      for (const [k, r] of refByKey) {
        const d = typoDistance(key, k);
        if (d <= typos && d < bestD) { bestD = d; best = r; }
      }
      if (best) assign(id, best, 'typo');
    }
  }
  // 3. pairs proposed by the LLM — each reference concept is matched only once
  if (opt.matching === 'llm' && llm) {
    for (const { id } of unmatched) {
      const r = llm.concepts[id];
      if (!matchedTo[id] && r && refIds.has(r) && !usedRef.has(r)) assign(id, r, 'llm');
    }
  }

  // --- Propositions: same (matched) end points, and optionally same phrase
  // and direction. In LLM mode, the model's pairs fill in the remaining ones.
  const endsMatch = (s: string, t: string, dir: string, r: Mini['edges'][number]) => {
    const undirected = !opt.direction || dir !== 'forward' || r.data.direction !== 'forward';
    if (opt.direction && dir !== r.data.direction) return false;
    return (s === r.source && t === r.target) || (undirected && s === r.target && t === r.source);
  };
  const refEdgeIds = new Set(ref.edges.map((e) => e.id));
  const edgeStatus: ComparisonResult['edgeStatus'] = {};
  const edgeKind: ComparisonResult['edgeKind'] = {};
  const edgeMatchedTo: ComparisonResult['edgeMatchedTo'] = {};
  const found = new Set<string>();
  for (const e of own.edges) {
    const s = matchedTo[e.source];
    const t = matchedTo[e.target];
    const candidates = s && t
      ? ref.edges.filter((r) => endsMatch(s, t, e.data.direction, r) && (!opt.edgeLabels || same(e.data.label, r.data.label)))
      : [];
    const hit = candidates.find((r) => !found.has(r.id)) ?? candidates[0]; // prefer one not yet matched
    edgeStatus[e.id] = hit ? 'shared' : 'extra';
    if (hit) {
      found.add(hit.id);
      edgeKind[e.id] = opt.edgeLabels && norm(e.data.label) !== norm(hit.data.label) ? 'typo' : 'concepts';
      edgeMatchedTo[e.id] = hit.id;
    }
  }
  if (opt.matching === 'llm' && llm) {
    for (const e of own.edges) {
      const r = llm.propositions[e.id];
      if (edgeStatus[e.id] === 'extra' && r && refEdgeIds.has(r) && !found.has(r)) {
        edgeStatus[e.id] = 'shared';
        edgeKind[e.id] = 'llm';
        edgeMatchedTo[e.id] = r;
        found.add(r);
      }
    }
  }

  const nodeStatus: ComparisonResult['nodeStatus'] = {};
  for (const n of own.nodes) nodeStatus[n.id] = matchedTo[n.id] ? 'shared' : 'extra';
  const presentRef = new Set(Object.values(matchedTo));
  const missingNodes = ref.nodes.filter((n) => !presentRef.has(n.id)).map((n) => n.id);
  const missingEdges = ref.edges.filter((e) => !found.has(e.id)).map((e) => e.id);

  const sharedNodes = Object.values(nodeStatus).filter((x) => x === 'shared').length;
  const sharedEdges = Object.values(edgeStatus).filter((x) => x === 'shared').length;
  const pct = (a: number, b: number) => (b ? a / b : 0);
  return {
    nodeStatus,
    edgeStatus,
    matchedTo,
    matchKind,
    edgeKind,
    edgeMatchedTo,
    missingNodes,
    missingEdges,
    nodeRecall: pct(presentRef.size, ref.nodes.length),
    edgeRecall: pct(found.size, ref.edges.length),
    nodePrecision: pct(sharedNodes, own.nodes.length),
    edgePrecision: pct(sharedEdges, own.edges.length),
  };
}
