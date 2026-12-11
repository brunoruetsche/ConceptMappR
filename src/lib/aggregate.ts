// Aggregation of several concept maps into one (as in the original
// ConceptMappR): concepts are pooled by label, links by their two concepts
// (and, if wanted, linking phrase and direction). Each concept and link counts
// the number of maps it occurs in. The aggregated map shows those found in at
// least `minCount` maps.

import { typoDistance } from './analysis';
import { DEFAULT_LINK, DEFAULT_NODE, nodeText, type ConceptMap, type Direction } from './model';

export type AggregateOptions = {
  /** exact labels; labels a few typos apart; or labels a language model finds to mean the same. */
  matching: 'exact' | 'typos' | 'llm';
  ignoreCase: boolean;
  /** Allowed typos with matching 'typos'. */
  typos: number;
  /** Links only count as the same when their linking phrases match. */
  edgeLabels: boolean;
  /** Links only count as the same when they point the same way. */
  direction: boolean;
};

export const DEFAULT_AGGREGATE: AggregateOptions = { matching: 'exact', ignoreCase: true, typos: 1, edgeLabels: false, direction: false };

export type AggregateNode = {
  id: string;
  label: string;
  /** Other labels merged into this concept (other spellings, synonyms). */
  variants?: string[];
  count: number;
  maps: number[];
  position: { x: number; y: number };
};
export type AggregateEdge = {
  id: string;
  source: string;
  target: string;
  /** The most frequent linking phrase. */
  label: string;
  /** All linking phrases used for this link, most frequent first. */
  phrases?: { label: string; count: number }[];
  direction: Direction;
  count: number;
  maps: number[];
};

/** Stored with an aggregated map (ConceptMap.aggregate). */
export type AggregateInfo = {
  /** The source maps (id: in the library when aggregated; may be gone since). */
  maps: { id?: string; title: string; from?: string }[];
  options: AggregateOptions;
  minCount: number;
  /** Show all linking phrases of a link (with counts), not only the most frequent one. */
  allPhrases?: boolean;
  /** Hide how often concepts and links occur: no badges, default size and line width (tooltips still tell). */
  hideCounts?: boolean;
  nodes: AggregateNode[];
  edges: AggregateEdge[];
};

/** Most frequent value; on ties, one that starts with a capital letter (“Agriculture” over “agriculture”), else the first. */
function mostFrequent(values: string[]): string {
  const n = new Map<string, number>();
  for (const v of values) n.set(v, (n.get(v) ?? 0) + 1);
  const capital = (v: string) => (/^\p{Lu}/u.test(v) ? 1 : 0);
  let best = values[0];
  for (const [v, c] of n) {
    const b = n.get(best) ?? 0;
    if (c > b || (c === b && capital(v) > capital(best))) best = v;
  }
  return best;
}

/** The label as it is compared: spaces tidied, and lower case unless case matters. */
export const normLabel = (s: string, ignoreCase: boolean) => {
  const t = s.replace(/\s+/g, ' ').trim();
  return ignoreCase ? t.toLowerCase() : t;
};

/**
 * @param synonyms with matching 'llm': normalized label -> normalized label of
 *   its group representative (see llm.ts groupSynonyms).
 */
export function aggregateMaps(maps: Pick<ConceptMap, 'nodes' | 'edges'>[], opt: AggregateOptions, synonyms?: Map<string, string>) {
  const norm = (s: string) => normLabel(s, opt.ignoreCase);
  const typos = opt.matching === 'typos' ? opt.typos : 0;

  // --- Concepts: one cluster per label (or per group of labels within the allowed typos).
  const clusters: { key: string; labels: string[]; maps: Set<number> }[] = [];
  const byKey = new Map<string, number>();
  const clusterOf = (label: string): number => {
    const own = norm(label);
    const key = (opt.matching === 'llm' && synonyms?.get(own)) || own;
    const hit = byKey.get(key);
    if (hit !== undefined) return hit;
    if (typos > 0) {
      let best = -1;
      let bestD = Infinity;
      clusters.forEach((c, i) => {
        const d = typoDistance(key, c.key);
        if (d <= typos && d < bestD) { bestD = d; best = i; }
      });
      if (best >= 0) { byKey.set(key, best); return best; }
    }
    clusters.push({ key, labels: [], maps: new Set() });
    byKey.set(key, clusters.length - 1);
    return clusters.length - 1;
  };
  const nodeCluster = maps.map((m, i) => {
    const own = new Map<string, number>();
    for (const n of m.nodes) {
      const label = nodeText(n.data).replace(/\s+/g, ' ').trim();
      const c = clusterOf(label);
      clusters[c].labels.push(label);
      clusters[c].maps.add(i);
      own.set(n.id, c);
    }
    return own;
  });

  // --- Links: same two concepts, optionally same phrase and direction.
  type Occ = { a: number; b: number; label: string; dir: Direction; map: number };
  const groups = new Map<string, Occ[]>();
  maps.forEach((m, i) => {
    const seen = new Set<string>();
    for (const e of m.edges) {
      const a = nodeCluster[i].get(e.source);
      const b = nodeCluster[i].get(e.target);
      if (a === undefined || b === undefined || a === b) continue;
      const [lo, hi] = a < b ? [a, b] : [b, a];
      let key = `${lo}-${hi}`;
      if (opt.direction) key += e.data.direction === 'forward' ? (a < b ? '>' : '<') : `:${e.data.direction}`;
      if (opt.edgeLabels) key += `|${norm(e.data.label)}`;
      if (seen.has(key)) continue; // count each link once per map
      seen.add(key);
      groups.set(key, [...(groups.get(key) ?? []), { a, b, label: e.data.label.trim(), dir: e.data.direction, map: i }]);
    }
  });

  const nodes: AggregateNode[] = clusters.map((c, i) => {
    const label = mostFrequent(c.labels);
    const variants = [...new Set(c.labels.filter((l) => norm(l) !== norm(label)))];
    return {
      id: `agg-n${i}`,
      label,
      ...(variants.length ? { variants } : {}),
      count: c.maps.size,
      maps: [...c.maps].sort((x, y) => x - y),
      position: { x: 0, y: 0 },
    };
  });
  let k = 0;
  const edges: AggregateEdge[] = [...groups.values()].map((occ) => {
    // Orientation of the first occurrence; the direction is kept only when all maps agree.
    const { a, b } = occ[0];
    const rel = occ.map((o) => (o.dir === 'forward' ? (o.a === a ? 'forward' : 'backward') : o.dir));
    const same = rel.every((d) => d === rel[0]);
    const flip = same && rel[0] === 'backward';
    const labels = occ.map((o) => o.label).filter(Boolean);
    return {
      id: `agg-e${k++}`,
      source: nodes[flip ? b : a].id,
      target: nodes[flip ? a : b].id,
      ...phrasesOf(labels),
      direction: same ? (rel[0] === 'backward' ? 'forward' : (rel[0] as Direction)) : 'none',
      count: occ.length,
      maps: occ.map((o) => o.map),
    };
  });
  return { nodes, edges };
}

/**
 * Linking phrases of a link with how often they occur (case ignored), most
 * frequent first, and the one shown (the most frequent). Each phrase is written
 * as most maps wrote it; on ties as it came first (phrases are usually lower case).
 */
function phrasesOf(labels: string[]): { label: string; phrases: { label: string; count: number }[] } {
  const groups = new Map<string, string[]>();
  for (const l of labels) {
    const k = l.replace(/\s+/g, ' ').trim().toLowerCase();
    if (k) groups.set(k, [...(groups.get(k) ?? []), l]);
  }
  const spelling = (ls: string[]) => {
    const n = new Map<string, number>();
    for (const l of ls) n.set(l, (n.get(l) ?? 0) + 1);
    return [...n].reduce((best, cur) => (cur[1] > best[1] ? cur : best))[0];
  };
  const phrases = [...groups.values()]
    .map((ls, i) => ({ label: spelling(ls), count: ls.length, i }))
    .sort((x, y) => y.count - x.count || x.i - y.i)
    .map(({ label, count }) => ({ label, count }));
  return { label: phrases[0]?.label ?? '', phrases };
}

/**
 * Default threshold, as in the original app: with many links, show about as
 * many links as an average map has; otherwise show everything.
 */
export function defaultMinCount(edges: AggregateEdge[], mapCount: number): number {
  if (edges.length <= 30 || mapCount < 2) return 1;
  const sorted = [...edges].sort((x, y) => y.count - x.count);
  const avg = Math.max(1, Math.round(edges.reduce((s, e) => s + e.count, 0) / mapCount));
  return sorted[Math.min(avg, sorted.length) - 1].count;
}

/** Maps a count to 0–1 between the smallest and largest count present (0.5 if all are equal). */
function scale(counts: number[]) {
  const lo = Math.min(...counts);
  const hi = Math.max(...counts);
  return (c: number) => (hi > lo ? (c - lo) / (hi - lo) : 0.5);
}

/** The range of counts, for the legend and phrase colors. */
export function countRange(counts: number[]): [number, number] | null {
  return counts.length ? [Math.min(...counts), Math.max(...counts)] : null;
}

/**
 * The visible part of an aggregated map: links found in at least minCount
 * maps, their concepts, and concepts found in at least minCount maps. Size
 * and line width grow with the count.
 */
/** Short name of a source map: who sent it, else its title. */
export const sourceName = (m: AggregateInfo['maps'][number]) => m.from || m.title;

export function aggregateView(info: AggregateInfo): Pick<ConceptMap, 'nodes' | 'edges'> {
  const total = info.maps.length;
  const edges = info.edges.filter((e) => e.count >= info.minCount);
  const keep = new Set(edges.flatMap((e) => [e.source, e.target]));
  const nodes = info.nodes.filter((n) => n.count >= info.minCount || keep.has(n.id));
  // Size, line width and badge color span the range of counts in the whole aggregated map
  // (relative to the values present: with counts of 80–94 of 100, 80 is small and 94 large),
  // not only of what is shown, so they stay the same when the threshold changes.
  const fn = scale(info.nodes.map((n) => n.count));
  const fe = scale(info.edges.map((e) => e.count));
  const range = countRange(info.edges.map((x) => x.count));
  return {
    nodes: nodes.map((n) => ({
      id: n.id,
      position: n.position,
      data: {
        ...DEFAULT_NODE, label: n.label, fontSize: info.hideCounts ? DEFAULT_NODE.fontSize : Math.round(13 + 11 * fn(n.count)),
        count: n.count, total, scale: fn(n.count), sources: n.maps, ...(n.variants ? { variants: n.variants } : {}),
      },
    })),
    edges: edges.map((e) => ({
      id: e.id,
      source: e.source,
      target: e.target,
      data: {
        ...DEFAULT_LINK, label: e.label, direction: e.direction, width: info.hideCounts ? DEFAULT_LINK.width : Math.round((1.5 + 5.5 * fe(e.count)) * 2) / 2,
        count: e.count, total, scale: fe(e.count), range, sources: e.maps, ...(e.phrases ? { phrases: e.phrases } : {}),
      },
    })),
  };
}
