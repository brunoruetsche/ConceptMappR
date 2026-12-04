import type { Edge, Node } from '@xyflow/svelte';

// ---------------------------------------------------------------------------
// Data model
// Nodes and edges are identified by stable ids, never by their label. Labels
// may repeat or be empty (e.g. image-only nodes); matching labels is a separate
// analysis step (see analysis.ts).
// ---------------------------------------------------------------------------

export type Shape = 'rounded' | 'rectangle' | 'ellipse' | 'diamond' | 'hexagon';
export type ImageMode = 'image' | 'caption';
export type Direction = 'none' | 'forward' | 'both';

export type ConceptData = {
  label: string;
  shape: Shape;
  fill: string;
  stroke: string;
  textColor: string;
  fontSize: number;
  image?: string; // data URL
  imageMode?: ImageMode;
  [key: string]: unknown;
};

export type LinkData = {
  label: string;
  direction: Direction;
  color: string;
  width: number;
  fontSize: number;
  [key: string]: unknown;
};

export type ConceptNode = Node<ConceptData, 'concept'>;
export type LinkEdge = Edge<LinkData, 'link'>;

/**
 * Arrangements of a map: the user's own ("manual") positions, kept when an
 * automatic layout is applied, and a fingerprint of the last automatic layout
 * (to tell whether the current positions are still exactly that layout).
 */
export type MapLayouts = {
  manual?: Record<string, { x: number; y: number }>;
  auto?: { kind: string; key: string };
};

/**
 * Color for a value on a 0–1 scale (share of the maximum, or of all maps): light
 * apricot for low, dark orange-red for high, with readable text. Used for the
 * numbers in the Analyze tab and in aggregated maps.
 */
export function scaleColor(f: number): { background: string; text: string } {
  const light = 82 - f * 42;
  return { background: `hsl(${28 - f * 18} ${70 + f * 25}% ${light}%)`, text: light > 62 ? '#7c2d12' : '#fff' };
}

/** Fingerprint of concept positions (rounded, order-independent). */
export const positionsKey = (nodes: { id: string; position: { x: number; y: number } }[]) =>
  nodes
    .map((n) => `${n.id}:${Math.round(n.position.x)},${Math.round(n.position.y)}`)
    .sort()
    .join('|');

/** Serialized map — the file format (".cmap.json") and what is stored. */
export type ConceptMap = {
  format: 'conceptmappr';
  version: 1;
  id: string;
  title: string;
  focusQuestion: string;
  createdAt: number;
  updatedAt: number;
  nodes: {
    id: string;
    position: { x: number; y: number };
    width?: number;
    height?: number;
    data: ConceptData;
  }[];
  edges: { id: string; source: string; target: string; data: LinkData }[];
  layouts?: MapLayouts;
  /** Set on maps built by aggregating others (see aggregate.ts). */
  aggregate?: import('./aggregate').AggregateInfo;
  /** Name of the person who sent this map (see share.ts). */
  receivedFrom?: string;
  /** Group in the map library, e.g. a class. */
  group?: string;
  /** Who made the map; written into exported files, read when importing them. */
  author?: string;
};

export const DEFAULT_NODE: ConceptData = {
  label: '',
  shape: 'rounded',
  fill: '#ffffff',
  stroke: '#dfe3ec',
  textColor: '#0f172a',
  fontSize: 15,
};

export const DEFAULT_LINK: LinkData = {
  label: '',
  direction: 'forward',
  color: '#94a3b8',
  width: 1.5,
  fontSize: 12,
};

/** Color themes for concepts: a soft fill with a matching outline and text color. */
export const THEMES: { name: string; fill: string; stroke: string; text: string }[] = [
  { name: 'White', fill: '#ffffff', stroke: '#dfe3ec', text: '#0f172a' },
  { name: 'Indigo', fill: '#eef2ff', stroke: '#c7d2fe', text: '#312e81' },
  { name: 'Sky', fill: '#f0f9ff', stroke: '#bae6fd', text: '#0c4a6e' },
  { name: 'Emerald', fill: '#ecfdf5', stroke: '#a7f3d0', text: '#064e3b' },
  { name: 'Amber', fill: '#fffbeb', stroke: '#fde68a', text: '#78350f' },
  { name: 'Rose', fill: '#fff1f2', stroke: '#fecdd3', text: '#881337' },
  { name: 'Violet', fill: '#f5f3ff', stroke: '#ddd6fe', text: '#4c1d95' },
  { name: 'Ink', fill: '#1e293b', stroke: '#1e293b', text: '#ffffff' },
];
/**
 * Canvas styles: how the map is drawn, independent of the map data. A style
 * restyles concepts and links through CSS (see app.css, `.canvas[data-style]`)
 * and sets the canvas ground, its pattern and the export background.
 */
export type CanvasStyle = 'soft' | 'ink' | 'studio' | 'night';
export const CANVAS_STYLES: Record<
  CanvasStyle,
  { label: string; hint: string; ground: string; pattern: string; lines: boolean; exportBg: string }
> = {
  soft: { label: 'Soft cards', hint: 'Your colours, soft shadows', ground: '#f8fafc', pattern: '#d9dee8', lines: false, exportBg: '#ffffff' },
  ink: { label: 'Ink diagram', hint: 'Black outlines, like a textbook figure', ground: '#ffffff', pattern: '#eef0f4', lines: true, exportBg: '#ffffff' },
  studio: { label: 'Learning studio', hint: 'Solid colour pills', ground: '#fbf8f3', pattern: '#ebe4d8', lines: false, exportBg: '#fbf8f3' },
  night: { label: 'Night canvas', hint: 'Dark canvas for projectors', ground: '#0b1120', pattern: '#1e293b', lines: false, exportBg: '#0b1120' },
};

export const STROKES = ['#dfe3ec', '#6366f1', '#0ea5e9', '#10b981', '#f59e0b', '#f43f5e', '#8b5cf6', '#0f172a'];
export const LINK_COLORS = ['#94a3b8', '#6366f1', '#0ea5e9', '#10b981', '#f59e0b', '#f43f5e', '#0f172a'];

/** Default colors of earlier versions, replaced by the current defaults on load. */
const LEGACY: Record<string, string> = { '#e8f0fe': '#ffffff', '#4c6ef5': '#dfe3ec', '#1b1f3b': '#0f172a', '#7c8197': '#94a3b8' };
const modernize = <T extends Record<string, unknown>>(d: T, keys: (keyof T)[]): T => {
  const out = { ...d };
  for (const k of keys) if (typeof out[k] === 'string' && LEGACY[out[k] as string]) out[k] = LEGACY[out[k] as string] as T[keyof T];
  return out;
};

let counter = 0;
export const uid = (prefix: string) =>
  `${prefix}-${Date.now().toString(36)}${(counter++).toString(36)}${Math.random().toString(36).slice(2, 6)}`;

export function emptyMap(title = 'Untitled map'): ConceptMap {
  const now = Date.now();
  return {
    format: 'conceptmappr',
    version: 1,
    id: uid('map'),
    title,
    focusQuestion: '',
    createdAt: now,
    updatedAt: now,
    nodes: [],
    edges: [],
  };
}

export function makeNode(label: string, position: { x: number; y: number }, data: Partial<ConceptData> = {}): ConceptNode {
  return { id: uid('n'), type: 'concept', position, data: { ...DEFAULT_NODE, ...data, label } };
}

export function makeEdge(source: string, target: string, data: Partial<LinkData> = {}): LinkEdge {
  return { id: uid('e'), type: 'link', source, target, data: { ...DEFAULT_LINK, ...data } };
}

/** React Flow state -> serialized map (drops UI-only fields like `selected`). */
export function toMap(meta: ConceptMap, nodes: ConceptNode[], edges: LinkEdge[]): ConceptMap {
  return {
    ...meta,
    nodes: nodes.map((n) => ({
      id: n.id,
      position: { x: Math.round(n.position.x), y: Math.round(n.position.y) },
      ...(n.width ? { width: Math.round(n.width) } : {}),
      ...(n.height ? { height: Math.round(n.height) } : {}),
      data: n.data,
    })),
    edges: edges.map((e) => ({ id: e.id, source: e.source, target: e.target, data: e.data! })),
  };
}

export function fromMap(map: ConceptMap): { nodes: ConceptNode[]; edges: LinkEdge[] } {
  return {
    nodes: map.nodes.map((n) => ({
      id: n.id,
      type: 'concept',
      position: n.position,
      ...(n.width ? { width: n.width } : {}),
      ...(n.height ? { height: n.height } : {}),
      data: modernize({ ...DEFAULT_NODE, ...n.data }, ['fill', 'stroke', 'textColor']),
    })),
    edges: map.edges.map((e) => ({
      id: e.id,
      type: 'link',
      source: e.source,
      target: e.target,
      data: modernize({ ...DEFAULT_LINK, ...e.data }, ['color']),
    })),
  };
}

/** Label used for analysis/LLM; image-only nodes without a label get a placeholder. */
export const nodeText = (d: ConceptData) => d.label.trim() || (d.image ? '(image)' : '(unnamed)');
