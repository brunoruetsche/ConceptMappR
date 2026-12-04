// The analysis workbook (.xlsx): everything about the open map in one file,
// like the analysis download of the original ConceptMappR. Sheets depend on
// the map: always an overview, concepts and links; with a reference map the
// comparison; for an aggregated map all concepts and links with their source
// maps, and the measures of each source map.

import writeExcelFile from 'write-excel-file/universal';
import { mapMeasures, type ComparisonResult, type CompareOptions, type Measures } from './analysis';
import { sourceName, type AggregateInfo } from './aggregate';
import { nodeText, type ConceptMap, type Direction } from './model';
import { t } from './i18n.svelte';

type Cell = { value: string | number; type?: StringConstructor | NumberConstructor; fontWeight?: 'bold'; format?: string } | null;
type Row = Cell[];
export type Sheet = { sheet: string; data: Row[]; columns: { width: number }[] };

export type WorkbookInput = {
  map: ConceptMap;
  /** Exported at (shown in the overview). */
  date: string;
  comparison?: { ref: ConceptMap; result: ComparisonResult; options: CompareOptions };
  /** For aggregated maps: the source maps still in the library, by id. */
  sources?: Map<string, ConceptMap>;
};

const text = (v: string | undefined | null): Cell => ({ value: v ?? '', type: String });
const num = (v: number, decimals = 0): Cell => ({ value: v, type: Number, ...(decimals ? { format: `0.${'0'.repeat(decimals)}` } : {}) });
const pct = (v: number): Cell => ({ value: v, type: Number, format: '0%' });
const head = (...labels: string[]): Row => labels.map((l) => ({ value: l, type: String, fontWeight: 'bold' }));
const arrow = (d: Direction) => (d === 'forward' ? '→' : d === 'both' ? '↔' : '–');
/** Sheet names: at most 31 characters, no []:*?/\ */
const sheetName = (s: string) => s.replace(/[[\]:*?/\\]/g, ' ').slice(0, 31);

function sheet(name: string, rows: Row[], widths: number[]): Sheet {
  return { sheet: sheetName(name), data: rows, columns: widths.map((width) => ({ width })) };
}

/** The measures of a map as rows of the overview. */
const measureRows = (m: Measures): Row[] => [
  [text(t('Concepts')), num(m.nodes)],
  [text(t('Isolated')), num(m.isolates)],
  [text(t('Links')), num(m.edges)],
  [text(t('Density')), num(m.density, 2)],
  [text(t('Diameter')), num(m.diameter)],
  [text(t('Avg. distance')), num(m.meanDistance, 2)],
];

export function buildWorkbook({ map, date, comparison, sources }: WorkbookInput): Sheet[] {
  const m = mapMeasures(map);
  const label = new Map(map.nodes.map((n) => [n.id, nodeText(n.data)]));
  const agg: AggregateInfo | undefined = map.aggregate;
  const total = agg?.maps.length ?? 0;
  const names = (idx: unknown) => (Array.isArray(idx) ? idx.map((i) => (agg?.maps[i] ? sourceName(agg.maps[i]) : '?')).join(', ') : '');
  const cmp = comparison?.result;
  const sheets: Sheet[] = [];

  // --- Overview
  const overview: Row[] = [
    head(t('Map'), ''),
    [text(t('Title')), text(map.title)],
    [text(t('Focus question')), text(map.focusQuestion)],
    [text(t('Exported')), text(date)],
    [],
    head(t('Measures'), ''),
    ...measureRows(m),
  ];
  if (agg) {
    overview.push(
      [],
      head(t('Aggregated map'), ''),
      [text(t('Source maps')), num(total)],
      [text(t('Shown: found in at least')), text(`${agg.minCount}/${total}`)],
      [text(t('Matching')), text(agg.options.matching === 'llm' ? 'LLM' : agg.options.matching === 'typos' ? `${t('Allow typos')} (${agg.options.typos})` : t('Exact'))],
      [text(t('All concepts')), num(agg.nodes.length)],
      [text(t('All links')), num(agg.edges.length)],
    );
  }
  if (comparison && cmp) {
    const o = comparison.options;
    overview.push(
      [],
      head(t('Comparison'), ''),
      [text(t('Reference map')), text(comparison.ref.title)],
      [text(t('Matching')), text(o.matching === 'llm' ? 'LLM' : o.matching === 'typos' ? `${t('Allow typos')} (${o.distance})` : t('Exact'))],
      [text(t('Ignore upper/lower case')), text(o.ignoreCase ? t('yes') : t('no'))],
      [text(t('Linking phrases must match')), text(o.edgeLabels ? t('yes') : t('no'))],
      [text(t('Direction must match')), text(o.direction ? t('yes') : t('no'))],
      [text(t('Reference concepts covered')), pct(cmp.nodeRecall)],
      [text(t('Reference propositions covered')), pct(cmp.edgeRecall)],
      [text(t('Own concepts in reference')), pct(cmp.nodePrecision)],
      [text(t('Own propositions in reference')), pct(cmp.edgePrecision)],
    );
  }
  sheets.push(sheet(t('Overview'), overview, [34, 60]));

  // --- Concepts of the map (as shown)
  const refLabel = comparison ? new Map(comparison.ref.nodes.map((n) => [n.id, nodeText(n.data)])) : null;
  const conceptStatus = (id: string) => {
    if (!cmp) return '';
    if (cmp.nodeStatus[id] !== 'shared') return t('only in my map');
    const k = cmp.matchKind[id];
    return k === 'exact' ? t('shared') : k === 'typo' ? t('similar (typos)') : t('similar (LLM)');
  };
  sheets.push(
    sheet(
      t('Concepts'),
      [
        head(
          t('Concept'), t('Degree'), t('Betweenness'), t('Closeness'),
          ...(cmp ? [t('Comparison'), t('Reference concept')] : []),
          ...(agg ? [t('In maps'), t('Share of maps'), t('Maps'), t('Also written as')] : []),
        ),
        ...map.nodes.map((n): Row => [
          text(label.get(n.id)),
          num(m.degree[n.id] ?? 0),
          num(m.betweenness[n.id] ?? 0, 2),
          num(m.closeness[n.id] ?? 0, 3),
          ...(cmp ? [text(conceptStatus(n.id)), text(refLabel!.get(cmp.matchedTo[n.id]) ?? '')] : []),
          ...(agg
            ? [num(Number(n.data.count ?? 0)), pct(Number(n.data.count ?? 0) / total), text(names(n.data.sources)), text(Array.isArray(n.data.variants) ? n.data.variants.join(', ') : '')]
            : []),
        ]),
      ],
      [30, 10, 13, 11, ...(cmp ? [18, 30] : []), ...(agg ? [10, 13, 50, 30] : [])],
    ),
  );

  // --- Links of the map (as shown)
  sheets.push(
    sheet(
      t('Links'),
      [
        head(t('From'), t('Linking phrase'), t('To'), t('Direction'), ...(cmp ? [t('Comparison')] : []), ...(agg ? [t('In maps'), t('Share of maps'), t('Maps'), t('Linking phrases')] : [])),
        ...map.edges.map((e): Row => [
          text(label.get(e.source)),
          text(e.data.label),
          text(label.get(e.target)),
          text(arrow(e.data.direction)),
          ...(cmp ? [text(cmp.edgeStatus[e.id] === 'shared' ? t('shared') : t('only in my map'))] : []),
          ...(agg
            ? [
                num(Number(e.data.count ?? 0)), pct(Number(e.data.count ?? 0) / total), text(names(e.data.sources)),
                text(Array.isArray(e.data.phrases) ? (e.data.phrases as { label: string; count: number }[]).map((p) => `${p.label} (${p.count})`).join(', ') : ''),
              ]
            : []),
        ]),
      ],
      [30, 24, 30, 10, ...(cmp ? [18] : []), ...(agg ? [10, 13, 50, 40] : [])],
    ),
  );

  // --- What the reference has and the map does not
  if (comparison && cmp) {
    const ref = comparison.ref;
    const rl = refLabel!;
    sheets.push(
      sheet(
        t('Missing from my map'),
        [
          head(t('Type'), t('From'), t('Linking phrase'), t('To')),
          ...cmp.missingNodes.map((id): Row => [text(t('Concept')), text(rl.get(id)), null, null]),
          ...cmp.missingEdges
            .map((id) => ref.edges.find((e) => e.id === id))
            .filter((e) => !!e)
            .map((e): Row => [text(t('Link')), text(rl.get(e.source)), text(e.data.label), text(rl.get(e.target))]),
        ],
        [12, 30, 24, 30],
      ),
    );
  }

  // --- Aggregation: everything, also what the threshold hides; and the source maps
  if (agg) {
    const shown = new Set(map.nodes.map((n) => n.id));
    const shownE = new Set(map.edges.map((e) => e.id));
    const aggLabel = new Map(agg.nodes.map((n) => [n.id, n.label]));
    const list = (idx: number[]) => idx.map((i) => (agg.maps[i] ? sourceName(agg.maps[i]) : '?')).join(', ');
    sheets.push(
      sheet(
        t('All concepts'),
        [
          head(t('Concept'), t('In maps'), t('Share of maps'), t('Shown'), t('Maps'), t('Also written as')),
          ...[...agg.nodes]
            .sort((a, b) => b.count - a.count || a.label.localeCompare(b.label))
            .map((n): Row => [text(n.label), num(n.count), pct(n.count / total), text(shown.has(n.id) ? t('yes') : t('no')), text(list(n.maps)), text(n.variants?.join(', '))]),
        ],
        [30, 10, 13, 8, 50, 30],
      ),
      sheet(
        t('All links'),
        [
          head(t('From'), t('Linking phrase'), t('To'), t('Direction'), t('In maps'), t('Share of maps'), t('Shown'), t('Maps'), t('Linking phrases')),
          ...[...agg.edges]
            .sort((a, b) => b.count - a.count)
            .map((e): Row => [
              text(aggLabel.get(e.source)), text(e.label), text(aggLabel.get(e.target)), text(arrow(e.direction)),
              num(e.count), pct(e.count / total), text(shownE.has(e.id) ? t('yes') : t('no')), text(list(e.maps)),
              text(e.phrases?.map((p) => `${p.label} (${p.count})`).join(', ')),
            ]),
        ],
        [30, 24, 30, 10, 10, 13, 8, 50, 40],
      ),
      sheet(
        t('Source maps'),
        [
          head(t('Title'), t('From'), t('Concepts'), t('Isolated'), t('Links'), t('Density'), t('Diameter'), t('Avg. distance')),
          ...agg.maps.map((s): Row => {
            const src = s.id ? sources?.get(s.id) : undefined;
            if (!src) return [text(s.title), text(s.from), text(t('(no longer in the library)'))];
            const sm = mapMeasures(src);
            return [text(s.title), text(s.from), num(sm.nodes), num(sm.isolates), num(sm.edges), num(sm.density, 2), num(sm.diameter), num(sm.meanDistance, 2)];
          }),
        ],
        [30, 18, 10, 10, 8, 10, 10, 13],
      ),
    );
  }
  return sheets;
}

/** The edge list as in the original app: from, linking phrase, to, arrowheads (0/1/2); isolated concepts alone. */
export function buildEdgeList(map: ConceptMap): Sheet[] {
  const label = new Map(map.nodes.map((n) => [n.id, nodeText(n.data)]));
  const used = new Set(map.edges.flatMap((e) => [e.source, e.target]));
  const heads = { none: 0, forward: 1, both: 2 } as const;
  const rows: Row[] = [
    ...map.edges.map((e): Row => [text(label.get(e.source)), text(e.data.label.replace(/\n/g, ' ')), text(label.get(e.target)), num(heads[e.data.direction])]),
    ...map.nodes.filter((n) => !used.has(n.id)).map((n): Row => [text(label.get(n.id))]),
  ];
  return [sheet(t('Edge list'), rows, [30, 24, 30, 10])];
}

export const workbookBlob = (sheets: Sheet[]) => writeExcelFile(sheets as Parameters<typeof writeExcelFile>[0]).toBlob();
