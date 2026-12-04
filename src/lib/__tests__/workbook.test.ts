import { describe, expect, it } from 'vitest';
import { aggregateMaps, aggregateView, DEFAULT_AGGREGATE, type AggregateInfo } from '../aggregate';
import { compareMaps, DEFAULT_COMPARE } from '../analysis';
import { parseTable } from '../io';
import { emptyMap, type ConceptMap } from '../model';
import { buildEdgeList, buildWorkbook, workbookBlob, type Sheet } from '../workbook';

const map = (tsv: string, title = 'Map') => parseTable(tsv, title);
const cells = (s: Sheet) => s.data.map((r) => r.map((c) => (c ? c.value : '')));
const find = (sheets: Sheet[], name: string) => sheets.find((s) => s.sheet === name)!;

const mia = map('Sun\theats\tEarth\nEarth\thas\tWater\nMoon\n', 'Mia');
const noah = map('sun\twarms\tEarth\nWater\tforms\tClouds\n', 'Noah');

describe('analysis workbook', () => {
  it('has overview, concepts and links for a plain map', () => {
    const sheets = buildWorkbook({ map: mia, date: 'today' });
    expect(sheets.map((s) => s.sheet)).toEqual(['Overview', 'Concepts', 'Links']);
    const overview = cells(find(sheets, 'Overview'));
    expect(overview).toContainEqual(['Title', 'Mia']);
    expect(overview).toContainEqual(['Isolated', 1]);
    const concepts = cells(find(sheets, 'Concepts'));
    expect(concepts[0]).toEqual(['Concept', 'Degree', 'Betweenness', 'Closeness']);
    expect(concepts.find((r) => r[0] === 'Earth')![1]).toBe(2);
    expect(cells(find(sheets, 'Links'))).toContainEqual(['Sun', 'heats', 'Earth', '→']);
  });

  it('adds the comparison and what is missing', () => {
    const result = compareMaps(mia, noah, DEFAULT_COMPARE);
    const sheets = buildWorkbook({ map: mia, date: 'today', comparison: { ref: noah, result, options: DEFAULT_COMPARE } });
    expect(sheets.map((s) => s.sheet)).toEqual(['Overview', 'Concepts', 'Links', 'Missing from my map']);
    const concepts = cells(find(sheets, 'Concepts'));
    expect(concepts.find((r) => r[0] === 'Sun')!.slice(4)).toEqual(['shared', 'sun']);
    expect(concepts.find((r) => r[0] === 'Moon')![4]).toBe('only in my map');
    expect(cells(find(sheets, 'Missing from my map'))).toContainEqual(['Concept', 'Clouds', '', '']);
    expect(cells(find(sheets, 'Overview'))).toContainEqual(['Reference map', 'Noah']);
  });

  it('lists all concepts, links and source maps of an aggregated map', () => {
    const maps = [mia, noah].map((m) => ({ ...m, receivedFrom: m.title }));
    const r = aggregateMaps(maps, DEFAULT_AGGREGATE);
    const info: AggregateInfo = { maps: maps.map((m) => ({ id: m.id, title: m.title, from: m.receivedFrom })), options: DEFAULT_AGGREGATE, minCount: 2, ...r };
    const agg: ConceptMap = { ...emptyMap('Class'), ...aggregateView(info), aggregate: info };
    const sheets = buildWorkbook({ map: agg, date: 'today', sources: new Map([[mia.id, mia]]) });
    expect(sheets.map((s) => s.sheet)).toEqual(['Overview', 'Concepts', 'Links', 'All concepts', 'All links', 'Source maps']);
    const all = cells(find(sheets, 'All concepts'));
    expect(all[1]).toEqual(['Earth', 2, 1, 'yes', 'Mia, Noah', '']);
    expect(all.find((row) => row[0] === 'Moon')!.slice(1, 4)).toEqual([1, 0.5, 'no']);
    expect(all.find((row) => row[0] === 'Sun')![5]).toBe(''); // "sun" only differs in case
    const sources = cells(find(sheets, 'Source maps'));
    expect(sources[1].slice(0, 5)).toEqual(['Mia', 'Mia', 3, 1, 2]);
    expect(sources[2][2]).toBe('(no longer in the library)');
  });

  it('writes the edge list like the original app and a real .xlsx file', async () => {
    const edges = cells(buildEdgeList(mia)[0]);
    expect(edges).toEqual([['Sun', 'heats', 'Earth', 1], ['Earth', 'has', 'Water', 1], ['Moon']]);
    const blob = await workbookBlob(buildWorkbook({ map: mia, date: 'today' }));
    const bytes = new Uint8Array(await blob.arrayBuffer());
    expect(String.fromCharCode(bytes[0], bytes[1])).toBe('PK'); // a zip, as .xlsx files are
    expect(bytes.length).toBeGreaterThan(2000);
  });
});
