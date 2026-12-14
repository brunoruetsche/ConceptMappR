import type { ConceptMap, Direction, LinkData } from './model';
import { DEFAULT_LINK, DEFAULT_NODE, emptyMap, nodeText, uid } from './model';
import { t } from './i18n.svelte';
import { de } from './i18n/de';

// ---------------------------------------------------------------------------
// Import — same formats as readFiles()/readCXL() in functions.R, plus the
// native JSON format. Returns `needsLayout` when the file had no positions.
// ---------------------------------------------------------------------------

export type Imported = { map: ConceptMap; needsLayout: boolean };

export async function importFile(file: File): Promise<Imported> {
  const ext = file.name.split('.').pop()?.toLowerCase();
  const title = file.name.replace(/\.(cmap\.json|json|csv|tsv|txt|cxl|xlsx)$/i, '');
  if (ext === 'xlsx') return { map: await parseXlsx(file, title), needsLayout: true };
  const text = await file.text();
  if (ext === 'json') return { map: parseJson(text), needsLayout: false };
  if (ext === 'cxl') return parseCxl(text, title);
  if (ext === 'csv' || ext === 'tsv' || ext === 'txt') return { map: parseTable(text, title), needsLayout: true };
  throw new Error(t('Unsupported file type: .{ext}', { ext: ext ?? '' }));
}

function parseJson(text: string): ConceptMap {
  const m = JSON.parse(text) as ConceptMap;
  if ((m as { format?: string }).format === 'conceptmappr-profile')
    throw new Error(t('this is a profile backup (all maps of a profile). Restore it on the profile screen: profile menu → Switch profile → Restore a profile from a backup file.'));
  if (m.format !== 'conceptmappr' || !Array.isArray(m.nodes)) throw new Error(t('Not a ConceptMappR JSON file'));
  return { ...m, id: uid('map'), updatedAt: Date.now() };
}

/** Minimal delimited-text parser with quote support. */
function splitRows(text: string, sep: string): string[][] {
  const rows: string[][] = [];
  let row: string[] = [];
  let cell = '';
  let quoted = false;
  for (let i = 0; i < text.length; i++) {
    const c = text[i];
    if (quoted) {
      if (c === '"' && text[i + 1] === '"') { cell += '"'; i++; }
      else if (c === '"') quoted = false;
      else cell += c;
    } else if (c === '"' && cell === '') quoted = true;
    else if (c === sep) { row.push(cell); cell = ''; }
    else if (c === '\n' || c === '\r') {
      if (c === '\r' && text[i + 1] === '\n') i++;
      row.push(cell); rows.push(row); row = []; cell = '';
    } else cell += c;
  }
  if (cell || row.length) { row.push(cell); rows.push(row); }
  return rows;
}

/**
 * Edge list "from, label, to[, arrowheads]" (0 = none, 1 = forward, 2 = both;
 * default 1) or a single-column node list. Separator detected like the R code.
 */
export function parseTable(text: string, title: string): ConceptMap {
  const lines = text.split(/\r?\n/);
  const count = (s: string) => lines.filter((l) => l.includes(s)).length;
  const sep = [',', ';', '\t'].sort((a, b) => count(b) - count(a))[0];
  return parseRows(splitRows(text, sep), title);
}

/** Rows of an edge list (see parseTable) as a map without layout. */
export function parseRows(rows: string[][], title: string): ConceptMap {
  const map = emptyMap(title);
  const byLabel = new Map<string, string>();
  const nodeFor = (raw: string) => {
    const label = raw.replace(/\s+/g, ' ').trim();
    if (!byLabel.has(label)) {
      const id = uid('n');
      byLabel.set(label, id);
      map.nodes.push({ id, position: { x: 0, y: 0 }, data: { ...DEFAULT_NODE, label } });
    }
    return byLabel.get(label)!;
  };
  for (const r of rows) {
    const [from = '', label = '', to = '', arrows = ''] = r.map((c) => c.trim());
    if (!from && !to) continue;
    if (!from || !to) { nodeFor(from || to); continue; } // isolate / node list
    const dir: Direction = arrows === '0' ? 'none' : arrows === '2' ? 'both' : 'forward';
    map.edges.push({
      id: uid('e'), source: nodeFor(from), target: nodeFor(to),
      data: { ...DEFAULT_LINK, label: label.replace(/\s+/g, ' '), direction: dir },
    });
  }
  return map;
}

/** Sheet names of the analysis workbook (workbook.ts), in every interface language. */
const names = (en: string) => [en, de[en as keyof typeof de]].filter(Boolean).map((n) => n.toLowerCase());
const ARROWHEADS: Record<string, string> = { '→': '1', '↔': '2', '–': '0' };

type XlsxCell = string | number | boolean | Date | null;
const cellText = (c: XlsxCell) => (c == null ? '' : c instanceof Date ? c.toISOString().slice(0, 10) : String(c));

/**
 * Excel: an edge list in the first sheet (Export → Edge list (Excel), or made
 * by hand), or the analysis workbook (Export → Analysis): its links and concepts.
 */
async function parseXlsx(file: File, title: string): Promise<ConceptMap> {
  const { default: readXlsxFile } = await import('read-excel-file/browser');
  let sheets: { sheet: string; data: XlsxCell[][] }[];
  try {
    sheets = (await readXlsxFile(file)) as typeof sheets;
  } catch {
    throw new Error(t('Not a readable Excel file (.xlsx)'));
  }
  const find = (en: string) => sheets.find((s) => names(en).includes(s.sheet.trim().toLowerCase()));
  const links = find('Links');
  const concepts = find('Concepts');
  if (links && concepts && find('Overview')) {
    // Analysis workbook: header row, then From, Linking phrase, To, Direction (→ ↔ –); concepts for the isolated ones.
    const rows = links.data.slice(1).map((r) => [cellText(r[0]), cellText(r[1]), cellText(r[2]), ARROWHEADS[cellText(r[3])] ?? '1']);
    const isolated = concepts.data.slice(1).map((r) => [cellText(r[0])]);
    return parseRows([...rows, ...isolated], title);
  }
  const map = parseRows((sheets[0]?.data ?? []).map((r) => r.map(cellText)), title);
  if (!map.nodes.length) throw new Error(t('The first sheet has no concepts. Expected one link per row: concept, linking phrase, concept.'));
  return map;
}

const rgbToHex = (rgba: string | null) => {
  if (!rgba) return undefined;
  const [r, g, b] = rgba.split(',').map(Number);
  if ([r, g, b].some((v) => Number.isNaN(v))) return undefined;
  return '#' + [r, g, b].map((v) => v.toString(16).padStart(2, '0')).join('');
};

/** CmapTools CXL: concepts and linking phrases joined by connections. */
export function parseCxl(text: string, title: string): Imported {
  const doc = new DOMParser().parseFromString(text, 'application/xml');
  if (doc.querySelector('parsererror')) throw new Error(t('Invalid CXL (XML) file'));
  const all = (tag: string) => Array.from(doc.getElementsByTagNameNS('*', tag));
  const map = emptyMap(doc.getElementsByTagNameNS('*', 'title')[0]?.textContent?.trim() || title);
  const clean = (s: string | null) => (s ?? '').replace(/\?{4}/g, '').replace(/\s+/g, ' ').trim();

  const appearance = new Map(all('concept-appearance').map((a) => [a.getAttribute('id'), a]));
  let hasPositions = false;
  const concepts = new Set<string>();
  for (const c of all('concept')) {
    const id = c.getAttribute('id')!;
    concepts.add(id);
    const a = appearance.get(id);
    const w = Number(a?.getAttribute('width')) || undefined;
    const h = Number(a?.getAttribute('height')) || undefined;
    const x = Number(a?.getAttribute('x'));
    const y = Number(a?.getAttribute('y'));
    if (a && !Number.isNaN(x)) hasPositions = true;
    const fill = rgbToHex(a?.getAttribute('background-color') ?? null);
    map.nodes.push({
      id,
      position: { x: (x || 0) - (w ?? 120) / 2, y: (y || 0) - (h ?? 40) / 2 },
      data: { ...DEFAULT_NODE, label: clean(c.getAttribute('label')), ...(fill ? { fill } : {}) },
    });
  }
  const phrases = new Map(all('linking-phrase').map((p) => [p.getAttribute('id')!, clean(p.getAttribute('label'))]));
  const conns = all('connection').map((c) => ({
    from: c.getAttribute('from-id')!,
    to: c.getAttribute('to-id')!,
    both: c.getAttribute('isBidirectional') === 'true',
  }));
  const linkData = (label: string, both: boolean): LinkData => ({ ...DEFAULT_LINK, label, direction: both ? 'both' : 'forward' });
  for (const c of conns) {
    if (concepts.has(c.from) && concepts.has(c.to)) {
      map.edges.push({ id: uid('e'), source: c.from, target: c.to, data: linkData('', c.both) });
    }
  }
  for (const [pid, label] of phrases) {
    const ins = conns.filter((c) => c.to === pid && concepts.has(c.from));
    const outs = conns.filter((c) => c.from === pid && concepts.has(c.to));
    for (const i of ins) for (const o of outs) {
      map.edges.push({ id: uid('e'), source: i.from, target: o.to, data: linkData(label, i.both || o.both) });
    }
  }
  return { map, needsLayout: !hasPositions };
}

// ---------------------------------------------------------------------------
// Export
// ---------------------------------------------------------------------------

export const toJson = (m: ConceptMap) => JSON.stringify(m, null, 2);

const csvCell = (s: string) => (/[",\n]/.test(s) ? `"${s.replace(/"/g, '""')}"` : s);

/** Edge list compatible with the R app (isolates written as single cells). */
export function toCsv(m: ConceptMap): string {
  const label = new Map(m.nodes.map((n) => [n.id, nodeText(n.data)]));
  const used = new Set(m.edges.flatMap((e) => [e.source, e.target]));
  const arrows = { none: 0, forward: 1, both: 2 } as const;
  const rows = m.edges.map((e) =>
    [label.get(e.source)!, e.data.label, label.get(e.target)!, String(arrows[e.data.direction])].map(csvCell).join(','),
  );
  for (const n of m.nodes) if (!used.has(n.id)) rows.push(csvCell(nodeText(n.data)));
  return rows.join('\n') + '\n';
}

const xmlEsc = (s: string) =>
  s.replace(/&/g, '&amp;').replace(/</g, '&lt;').replace(/>/g, '&gt;').replace(/"/g, '&quot;');
const hexToRgb = (hex: string) => {
  const v = parseInt(hex.slice(1), 16);
  return `${(v >> 16) & 255},${(v >> 8) & 255},${v & 255},255`;
};

export function toCxl(m: ConceptMap, sizes: Map<string, { w: number; h: number }>): string {
  const center = new Map<string, { x: number; y: number }>();
  const concepts: string[] = [];
  const conceptApp: string[] = [];
  for (const n of m.nodes) {
    const s = sizes.get(n.id) ?? { w: n.width ?? 120, h: n.height ?? 40 };
    const c = { x: Math.round(n.position.x + s.w / 2), y: Math.round(n.position.y + s.h / 2) };
    center.set(n.id, c);
    concepts.push(`<concept id="${n.id}" label="${xmlEsc(nodeText(n.data))}"/>`);
    conceptApp.push(
      `<concept-appearance id="${n.id}" x="${c.x}" y="${c.y}" width="${Math.round(s.w)}" height="${Math.round(s.h)}" background-color="${hexToRgb(n.data.fill)}"/>`,
    );
  }
  const phrases: string[] = [];
  const phraseApp: string[] = [];
  const conns: string[] = [];
  const connApp: string[] = [];
  const conn = (id: string, from: string, to: string, e: ConceptMap['edges'][number]) => {
    conns.push(`<connection id="${id}" from-id="${from}" to-id="${to}"${e.data.direction === 'both' ? ' isBidirectional="true"' : ''}/>`);
    connApp.push(`<connection-appearance id="${id}" arrowhead="${e.data.direction === 'none' ? 'no' : 'yes'}" thickness="${e.data.width}" color="${hexToRgb(e.data.color)}"/>`);
  };
  for (const e of m.edges) {
    if (!e.data.label.trim()) { conn(`${e.id}-c`, e.source, e.target, e); continue; }
    const a = center.get(e.source)!;
    const b = center.get(e.target)!;
    const pid = `${e.id}-p`;
    phrases.push(`<linking-phrase id="${pid}" label="${xmlEsc(e.data.label)}"/>`);
    phraseApp.push(`<linking-phrase-appearance id="${pid}" x="${Math.round((a.x + b.x) / 2)}" y="${Math.round((a.y + b.y) / 2)}"/>`);
    conn(`${e.id}-c1`, e.source, pid, e);
    conn(`${e.id}-c2`, pid, e.target, e);
  }
  const list = (tag: string, items: string[]) => `    <${tag}>\n${items.map((i) => `      ${i}`).join('\n')}\n    </${tag}>`;
  return `<?xml version="1.0" encoding="UTF-8"?>
<cmap xmlns="http://cmap.ihmc.us/xml/cmap/" xmlns:dc="http://purl.org/dc/elements/1.1/">
  <res-meta><dc:title>${xmlEsc(m.title)}</dc:title></res-meta>
  <map>
${list('concept-list', concepts)}
${list('linking-phrase-list', phrases)}
${list('connection-list', conns)}
${list('concept-appearance-list', conceptApp)}
${list('linking-phrase-appearance-list', phraseApp)}
${list('connection-appearance-list', connApp)}
  </map>
</cmap>
`;
}

export function download(filename: string, content: string | Blob, type = 'text/plain') {
  const blob = typeof content === 'string' ? new Blob([content], { type }) : content;
  const a = document.createElement('a');
  a.href = URL.createObjectURL(blob);
  a.download = filename;
  a.click();
  setTimeout(() => URL.revokeObjectURL(a.href), 1000);
}

export const safeName = (s: string) => s.replace(/[^\p{L}\p{N}_-]+/gu, '_').replace(/^_|_$/g, '') || 'concept-map';

/** Shrink uploaded images so maps stay small enough to store and export. */
export async function loadImage(file: File, max = 800): Promise<string> {
  const url = URL.createObjectURL(file);
  try {
    const img = new Image();
    img.src = url;
    await img.decode();
    const scale = Math.min(1, max / Math.max(img.width, img.height));
    const canvas = document.createElement('canvas');
    canvas.width = Math.round(img.width * scale);
    canvas.height = Math.round(img.height * scale);
    canvas.getContext('2d')!.drawImage(img, 0, 0, canvas.width, canvas.height);
    return canvas.toDataURL('image/webp', 0.85);
  } finally {
    URL.revokeObjectURL(url);
  }
}


