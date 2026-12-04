import { untrack } from 'svelte';
import type { Edge, Node, useSvelteFlow } from '@xyflow/svelte';
import { toPng, toSvg } from 'html-to-image';

import {
  CANVAS_STYLES,
  type CanvasStyle,
  type ConceptData,
  type ConceptMap,
  type ConceptNode,
  type Direction,
  type LinkData,
  type LinkEdge,
  emptyMap,
  fromMap,
  makeEdge,
  makeNode,
  nodeText,
  toMap,
  uid,
} from './model';
import { DEFAULT_COMPARE, compareMaps, computeMeasures, type CentralityKey } from './analysis';
import { download, importFile, loadImage, safeName, toCsv, toCxl, toJson } from './io';
import { computeLayout, type LayoutKind } from './layout';
import * as db from './storage';
import { fmtDate, t, tn } from './i18n.svelte';
import { DEFAULT_LLM, HAS_PROXY, LOCAL_OLLAMA, listModels, usableSettings, reconcileConcepts, reconcilePropositions, type LlmSettings, type Reconciliation, type Suggestion } from './llm';

// ---------------------------------------------------------------------------
// Types for suggested ("ghost") elements. They live in the same nodes/edges
// arrays as the real map and are told apart by their `type`.
// ---------------------------------------------------------------------------

export type GhostData = { label: string; rationale?: string; origin: 'compare' | 'assistant' };
export type GhostNode = Node<GhostData, 'ghost'>;
export type GhostEdgeData = { label: string; rationale?: string; origin: 'compare' | 'assistant'; direction?: Direction };
export type GhostEdge = Edge<GhostEdgeData, 'ghostLink'>;
export type AnyNode = ConceptNode | GhostNode;
export type ReplayKind = 'added' | 'removed' | 'changed' | 'same';
/** A step of a replay: a saved version (its time) or the current map. */
export type ReplayKey = number | 'now';
type Frame = ReturnType<typeof fromMap>;
export type ReplayCounts = { added: number; removed: number; changed: number; moved: number; links: number };

const clamp01 = (x: number) => Math.min(1, Math.max(0, x));
const ease = (x: number) => (x < 0.5 ? 2 * x * x : 1 - (-2 * x + 2) ** 2 / 2);
/** Progress of one phase of the replay, which runs from a to b of the whole. */
const phase = (t: number, a: number, b: number) => ease(clamp01((t - a) / (b - a)));
const lerp = (a: number, b: number, t: number) => a + (b - a) * t;
/** Names of the centrality measures (translated with t()). */
export const MEASURE_NAMES: Record<CentralityKey, string> = { degree: 'Degree', betweenness: 'Betweenness', closeness: 'Closeness' };

const sameData = (a: unknown, b: unknown) => JSON.stringify(a) === JSON.stringify(b);

/** What changed from one step of a replay to the next. */
function diffCounts(from: Frame, to: Frame): ReplayCounts {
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
export type AnyEdge = LinkEdge | GhostEdge;

export type Panel = 'style' | 'analyze' | 'compare' | 'assistant';
export type NodeOverlay = { ring?: string; badge?: string; title?: string };
export type EdgeOverlay = { color?: string };
/** An assistant suggestion plus the map elements it refers to or created. */
export type ResolvedSuggestion = Suggestion & {
  key: string;
  targetId?: string; // existing element concerned (relabel / flag) or anchor
  ghostNode?: string; // dashed concept created for add_concept
  ghostEdge?: string; // dashed link created for add_concept / add_link
};

type Flow = ReturnType<typeof useSvelteFlow>;

/** Rough node size before the browser has measured it (for import layouts). */
const estimateSize = (d: ConceptData) => ({
  w: Math.min(240, Math.max(90, nodeText(d).length * d.fontSize * 0.55 + 36)),
  h: 26 + d.fontSize * 1.4 * Math.ceil((nodeText(d).length * d.fontSize * 0.55) / 200),
});

async function layoutMap(map: ConceptMap, kind: LayoutKind = 'organic'): Promise<ConceptMap> {
  const pos = await computeLayout(
    kind,
    map.nodes.map((n) => ({ id: n.id, ...estimateSize(n.data) })),
    map.edges.map((e) => ({ id: e.id, source: e.source, target: e.target, label: e.data.label })),
  );
  return { ...map, nodes: map.nodes.map((n) => ({ ...n, position: pos.get(n.id) ?? n.position })) };
}

const snapshot = (nodes: ConceptNode[], edges: LinkEdge[]) =>
  JSON.stringify([
    nodes.map((n) => [n.id, Math.round(n.position.x), Math.round(n.position.y), n.width, n.height, n.data]),
    edges.map((e) => [e.id, e.source, e.target, e.data]),
  ]);
const saveKey = (m: ConceptMap) => JSON.stringify([m.title, m.focusQuestion, m.nodes, m.edges]);
const isGhost = (id: string) => id.startsWith('ghost');

// ---------------------------------------------------------------------------
// The workspace: all application state plus the actions that change it.
// Components import the single `app` instance and read/write it directly.
// ---------------------------------------------------------------------------

const STYLE_KEY = 'conceptmappr:canvasStyle';
function loadCanvasStyle(): CanvasStyle {
  try {
    const s = localStorage.getItem(STYLE_KEY);
    if (s && s in CANVAS_STYLES) return s as CanvasStyle;
  } catch { /* ignore */ }
  return 'soft';
}

class Workspace {
  // --- State -----------------------------------------------------------------
  meta = $state<ConceptMap | null>(null);
  nodes = $state.raw<AnyNode[]>([]); // bound to <SvelteFlow>
  edges = $state.raw<AnyEdge[]>([]);
  editingId = $state<string | null>(null);
  panel = $state<Panel>('style');
  sidebar = $state(true);
  /** How the map is drawn (a view setting of this browser, not part of the map). */
  canvasStyle = $state<CanvasStyle>(loadCanvasStyle());
  saveState = $state<'saved' | 'saving' | 'error'>('saved');
  /** Why the last save failed (shown until a save succeeds). */
  saveError = $state<string | null>(null);
  toast = $state.raw<{ msg: string; error: boolean } | null>(null);
  library = $state<db.MapSummary[]>([]);
  versions = $state<db.Version[]>([]);
  measure = $state<CentralityKey>('degree');
  refId = $state('');
  refMap = $state<ConceptMap | null>(null);
  cmpOpt = $state(DEFAULT_COMPARE);
  llm = $state<LlmSettings>(usableSettings(db.loadSettings(DEFAULT_LLM)));
  user = $state<db.User | null>(null);
  /**
   * Replay of how the map changed, through chosen steps (saved versions and/or
   * the current map) in time order. t runs from 0 (first step) to 1 (last).
   */
  replay = $state<{ keys: ReplayKey[]; t: number; playing: boolean; counts: ReplayCounts[] } | null>(null);
  /** Per element during a replay: how visible it is and how it changed. */
  replayFade = $state.raw<Record<string, { alpha: number; kind: ReplayKind }>>({});
  private replayData: { frames: Frame[]; now: Frame; saved: { nodes: AnyNode[]; edges: AnyEdge[] } } | null = null;
  private raf = 0;
  /** The profile's maps are being loaded (after sign-in). */
  loading = $state(false);
  /** Models installed on the LLM server (null = not checked yet). */
  models = $state<string[] | null>(null);
  modelStatus = $state<'checking' | 'ok' | 'error'>('checking');
  modelError = $state('');
  /** LLM matching result, valid for one reference map and one map state. */
  llmMatch = $state<{ refId: string; key: string; result: Reconciliation; rejected: string[] } | null>(null);
  llmBusy = $state(false);
  llmError = $state<string | null>(null);
  /** Suggestions from the assistant, shown as cards in the Assistant panel. */
  suggestions = $state<ResolvedSuggestion[]>([]);
  /** Flags (and unplaceable suggestions) the user dismissed. */
  dismissedSuggestions = $state<string[]>([]);
  /** Label changes proposed by the assistant, shown at the element: id -> proposal. */
  relabels = $state<Record<string, { label: string; rationale?: string }>>({});
  /** "Show on map" is active: missing elements follow the comparison live. */
  showingMissing = $state(false);

  flow: Flow | null = null; // set by the canvas
  lastSaved = '';
  private past: string[] = [];
  private future: string[] = [];
  private lastSnap = '';
  private clipboard: { nodes: ConceptNode[]; edges: LinkEdge[] } | null = null;
  private dismissed = new Set<string>(); // suggestions the user rejected

  // --- Derived ---------------------------------------------------------------
  concepts = $derived(this.nodes.filter((n): n is ConceptNode => n.type === 'concept'));
  links = $derived(this.edges.filter((e): e is LinkEdge => e.type === 'link'));
  ghostCount = $derived(
    this.nodes.length - this.concepts.length + this.edges.length - this.links.length + Object.keys(this.relabels).length,
  );
  selectedNodes = $derived(this.concepts.filter((n) => n.selected));
  selectedEdges = $derived(this.links.filter((e) => e.selected));
  dragging = $derived(this.nodes.some((n) => n.dragging));
  current = $derived(this.meta ? toMap(this.meta, this.concepts, this.links) : null);
  snapshotKey = $derived(snapshot(this.concepts, this.links));

  // Structure and labels only — measures are not recomputed while dragging,
  // because a derived string that stays equal does not notify its dependents.
  semanticKey = $derived(
    JSON.stringify([
      this.concepts.map((n) => [n.id, n.data.label, !!n.data.image]),
      this.links.map((e) => [e.id, e.source, e.target, e.data!.label, e.data!.direction]),
    ]),
  );
  semantic = $derived.by(() => {
    void this.semanticKey;
    return untrack(() => ({ nodes: this.current?.nodes ?? [], edges: this.current?.edges ?? [] }));
  });

  /** Cards disappear once their suggestion was accepted or dismissed. */
  openSuggestions = $derived(
    this.suggestions.filter((x) => {
      if (this.dismissedSuggestions.includes(x.key)) return false;
      if (x.type === 'add_concept') return !!x.ghostNode && this.nodes.some((n) => n.id === x.ghostNode);
      if (x.type === 'add_link' && x.ghostEdge) return this.edges.some((e) => e.id === x.ghostEdge);
      if (x.type === 'relabel' && x.targetId) return !!this.relabels[x.targetId];
      return true; // flags, and suggestions that could not be placed
    }),
  );

  measures = $derived(
    this.panel === 'analyze' ? computeMeasures({ ids: this.semantic.nodes.map((n) => n.id), edges: this.semantic.edges }) : null,
  );
  llmMatches = $derived.by(() => {
    const m = this.llmMatch;
    if (!m || m.refId !== this.refId) return null;
    const drop = new Set(m.rejected);
    const keep = (r: Record<string, string>) => Object.fromEntries(Object.entries(r).filter(([k]) => !drop.has(k)));
    return { concepts: keep(m.result.concepts), propositions: keep(m.result.propositions), notes: m.result.notes };
  });
  llmStale = $derived(!!this.llmMatch && this.llmMatch.refId === this.refId && this.llmMatch.key !== this.semanticKey);
  comparison = $derived(
    this.panel === 'compare' && this.refMap ? compareMaps(this.semantic, this.refMap, this.cmpOpt, this.llmMatches) : null,
  );

  nodeOverlay = $derived.by(() => {
    const no: Record<string, NodeOverlay> = {};
    if (this.measures) {
      const m = this.measures;
      const vals = m[this.measure];
      const max = Math.max(...Object.values(vals), 1e-9);
      for (const [id, v] of Object.entries(vals)) {
        const f = v / max;
        no[id] = m.degree[id] === 0
          ? { ring: '#adb5bd', badge: '0', title: t('Isolated concept') }
          : { ring: `hsl(${28 - f * 18} ${70 + f * 25}% ${82 - f * 42}%)`, badge: Number.isInteger(v) ? String(v) : v.toFixed(2), title: `${t(MEASURE_NAMES[this.measure])}: ${v.toFixed(3)}` };
      }
    }
    if (this.comparison) {
      const ref = this.refMap!;
      for (const [id, s] of Object.entries(this.comparison.nodeStatus)) {
        const kind = this.comparison.matchKind[id];
        if (s === 'extra') no[id] = { ring: 'var(--extra)', badge: '+', title: t('Not in reference map') };
        else if (kind === 'exact') no[id] = { ring: 'var(--ok)', badge: '✓', title: t('Also in reference map') };
        else {
          const other = ref.nodes.find((n) => n.id === this.comparison!.matchedTo[id]);
          no[id] = { ring: 'var(--fuzzy)', badge: '≈', title: t(kind === 'llm' ? 'Matched by the LLM: “{label}”' : 'Matched despite typos: “{label}”', { label: other ? nodeText(other.data) : '' }) };
        }
      }
    }
    return no;
  });

  edgeOverlay = $derived.by(() => {
    const eo: Record<string, EdgeOverlay> = {};
    if (this.comparison) {
      for (const [id, s] of Object.entries(this.comparison.edgeStatus)) eo[id] = { color: s === 'shared' ? '#2f9e44' : '#e8890c' };
    }
    return eo;
  });

  // --- Helpers -----------------------------------------------------------------
  setCanvasStyle(s: CanvasStyle) {
    this.canvasStyle = s;
    try { localStorage.setItem(STYLE_KEY, s); } catch { /* ignore */ }
  }
  notify(msg: string, error = false) {
    const t = { msg, error };
    this.toast = t;
    setTimeout(() => { if (this.toast === t) this.toast = null; }, error ? 9000 : 3500);
  }
  setMeta(patch: Partial<ConceptMap>) {
    if (this.meta) this.meta = { ...this.meta, ...patch };
  }
  fit(delay = 60) {
    setTimeout(() => this.flow?.fitView({ padding: 0.15, duration: 300 }), delay);
  }

  // --- Persistence ---------------------------------------------------------------
  /** Save the open map. Returns false if the browser refused to store it. */
  async flush(): Promise<boolean> {
    const m = this.current;
    if (!m || this.replay) return true; // a replay shows a preview, not the map
    const key = saveKey(m);
    if (key === this.lastSaved) return true;
    try {
      await db.saveMap({ ...m, updatedAt: Date.now() });
      this.lastSaved = key;
      this.saveError = null;
      this.library = await db.listMaps();
    } catch (e) {
      this.saveState = 'error';
      this.saveError = db.storageError(e);
      return false;
    }
    if (!this.needsSave()) this.saveState = 'saved';
    return true;
  }
  /** Before replacing the open map: make sure its changes are stored. */
  private async saved() {
    if (await this.flush()) return true;
    this.notify(t('Your latest changes are not saved yet, so the map was not switched. Retry saving or download the map first.'), true);
    return false;
  }
  /** Run a storage operation and tell people if it failed. */
  private async store<T>(what: string, f: () => Promise<T>): Promise<T | undefined> {
    try {
      return await f();
    } catch (e) {
      this.notify(`${what} ${db.storageError(e)}`, true);
      return undefined;
    }
  }
  needsSave() {
    return !!this.current && saveKey(this.current) !== this.lastSaved;
  }

  load(m: ConceptMap) {
    this.endReplay(false);
    if (this.refId.startsWith('version:')) { this.refId = ''; this.refMap = null; }
    const r = fromMap(m);
    this.meta = m;
    this.nodes = r.nodes;
    this.edges = r.edges;
    this.editingId = null;
    this.showingMissing = false;
    this.llmMatch = null;
    this.relabels = {};
    this.suggestions = [];
    this.dismissedSuggestions = [];
    this.past = [];
    this.future = [];
    this.lastSnap = snapshot(r.nodes, r.edges);
    this.lastSaved = saveKey(m);
    this.saveState = 'saved';
    this.saveError = null;
    try { localStorage.setItem(this.lastKey(), m.id); } catch { /* ignore */ }
    db.listVersions(m.id).then((v) => (this.versions = v));
    this.fit();
  }

  // --- Users ---------------------------------------------------------------------
  async login(user: db.User) {
    this.loading = true;
    await db.useUser(user);
    db.requestPersistence();
    this.user = user;
    try { localStorage.setItem('conceptmappr:user', user.id); } catch { /* ignore */ }
    this.refreshModels();
    try {
      await this.init();
    } finally {
      this.loading = false;
    }
  }

  async logout() {
    if (!(await this.saved())) return;
    this.closeMap();
    this.library = [];
    this.user = null;
  }

  /** No map open (also the state of a profile without maps). */
  private closeMap() {
    this.endReplay(false);
    this.meta = null;
    this.nodes = [];
    this.edges = [];
    this.versions = [];
    this.refId = '';
    this.refMap = null;
    this.llmMatch = null;
    this.showingMissing = false;
    this.relabels = {};
    this.suggestions = [];
    this.dismissedSuggestions = [];
    this.editingId = null;
    this.panel = 'style';
    this.past = [];
    this.future = [];
    this.lastSnap = '';
    this.lastSaved = '';
    this.saveState = 'saved';
    this.saveError = null;
  }

  /** Download the whole profile (all maps and versions) as one file. */
  async backupProfile() {
    const user = this.user;
    if (!user) return;
    await this.flush(); // a failed save is still shown in the banner; back up what is stored
    let data: db.ProfileBackup;
    try {
      data = await db.exportProfile(user);
    } catch (e) {
      return this.notify(`${t('The backup could not be created.')} ${db.storageError(e)}`, true);
    }
    const date = new Date().toISOString().slice(0, 10);
    download(`${safeName(user.name)}-conceptmappr-backup-${date}.json`, JSON.stringify(data), 'application/json');
    const u = await db.markBackedUp(user).catch(() => undefined);
    if (u && this.user?.id === u.id) this.user = u;
    this.notify(tn(data.maps.length, 'Backup of {n} map downloaded', 'Backup of {n} maps downloaded'));
  }

  private lastKey = () => `conceptmappr:last:${this.user?.id}`;

  async init() {
    let list = await db.listMaps();
    let first: string | undefined;
    if (list.length) {
      if (!(await db.isSeeded())) await db.markSeeded();
    } else if (!(await db.isSeeded())) {
      // A new profile starts with one empty map.
      const m = emptyMap(t('Untitled map'));
      await db.saveMap(m);
      await db.markSeeded();
      first = m.id;
      list = await db.listMaps();
    }
    this.library = list;
    if (!list.length) return this.closeMap();
    let last: string | null = null;
    try { last = localStorage.getItem(this.lastKey()); } catch { /* ignore */ }
    const id = first ?? (list.some((m) => m.id === last) ? last! : list[0].id);
    const m = await db.loadMap(id);
    if (m) this.load(m);
  }

  async open(id: string) {
    if (!(await this.saved())) return;
    const m = await db.loadMap(id);
    if (m) this.load(m);
  }

  async newMap() {
    if (!(await this.saved())) return;
    const m = emptyMap(t('Untitled map'));
    if (!(await this.store(t('The map could not be created.'), async () => { await db.saveMap(m); this.library = await db.listMaps(); return true; }))) return;
    this.load(m);
    this.panel = 'style';
  }

  async importFiles(files: FileList | File[], openLast = true) {
    if (!(await this.saved())) return null;
    let last: ConceptMap | null = null;
    for (const f of Array.from(files)) {
      try {
        const { map, needsLayout } = await importFile(f);
        last = needsLayout ? await layoutMap(map) : map;
      } catch (e) {
        this.notify(t('Could not import {file}: {msg}', { file: f.name, msg: (e as Error).message }), true);
        continue;
      }
      try {
        await db.saveMap(last);
      } catch (e) {
        last = null;
        this.notify(`${t('Could not store {file}.', { file: f.name })} ${db.storageError(e)}`, true);
      }
    }
    this.library = await db.listMaps();
    if (last && openLast) this.load(last);
    return last;
  }

  async duplicate(id: string) {
    if (!(await this.saved())) return;
    const m = await db.loadMap(id);
    if (!m) return;
    const copy = { ...structuredClone(m), id: uid('map'), title: t('{title} (copy)', { title: m.title }), createdAt: Date.now(), updatedAt: Date.now() };
    if (!(await this.store(t('The map could not be duplicated.'), async () => { await db.saveMap(copy); this.library = await db.listMaps(); return true; }))) return;
    this.load(copy);
  }

  async remove(id: string) {
    const prev = this.lastSaved;
    if (id === this.meta?.id) this.lastSaved = saveKey(this.current!); // don't save what is being deleted
    if (!(await this.store(t('The map could not be deleted.'), async () => { await db.deleteMap(id); return true; }))) {
      this.lastSaved = prev;
      return;
    }
    if (id === this.meta?.id) { this.saveState = 'saved'; this.saveError = null; }
    this.library = await db.listMaps();
    if (id === this.refId) this.refId = '';
    if (id === this.meta?.id) {
      if (this.library.length) await this.open(this.library[0].id);
      else this.closeMap();
    }
  }

  async saveVersion() {
    if (!this.current || this.replay) return;
    if (!(await this.flush())) return this.notify(t('The map could not be saved, so no version was stored.'), true);
    const m = this.current;
    const ok = await this.store(t('The version could not be saved.'), async () => {
      await db.saveVersion(m, `${m.nodes.length} concepts, ${m.edges.length} links`);
      this.versions = await db.listVersions(m.id);
      return true;
    });
    if (ok) this.notify(t('Version saved'));
  }

  restoreVersion(v: db.Version) {
    this.endReplay();
    const r = fromMap(v.map);
    this.nodes = r.nodes;
    this.edges = r.edges;
    this.setMeta({ title: v.map.title, focusQuestion: v.map.focusQuestion });
    this.notify(t('Version restored — undo with ⌘/Ctrl Z'));
  }

  /** Open a saved version as a map of its own (the current map stays as it is). */
  async versionAsMap(v: db.Version) {
    if (!(await this.saved())) return;
    const m: ConceptMap = { ...$state.snapshot(v.map), id: uid('map'), title: t('{title} (version {date})', { title: v.map.title, date: fmtDate(v.at) }), createdAt: Date.now(), updatedAt: Date.now() };
    if (!(await this.store(t('The map could not be created.'), async () => { await db.saveMap(m); this.library = await db.listMaps(); return true; }))) return;
    this.load(m);
    this.notify(t('The version is now a map of its own'));
  }

  /** Compare the current map with one of its saved versions. */
  compareWithVersion(v: db.Version) {
    this.panel = 'compare';
    this.setReference(`version:${v.at}`);
  }

  async setReference(id: string) {
    this.refId = id;
    this.llmError = null;
    if (id.startsWith('version:')) {
      const v = this.versions.find((x) => x.at === +id.slice(8));
      this.refMap = v ? $state.snapshot(v.map) : null;
      return;
    }
    this.refMap = id ? ((await db.loadMap(id)) ?? null) : null;
  }

  async runLlmMatching() {
    if (!this.refMap || !this.current) return;
    this.llmBusy = true;
    this.llmError = null;
    const key = this.semanticKey;
    const refId = this.refId;
    try {
      // Only ask about what exact matching could not resolve.
      const own = this.semantic;
      const ref = this.refMap;
      const exact = { ...this.cmpOpt, matching: 'exact' as const };
      const base = compareMaps(own, ref, exact);
      const extra = (st: Record<string, string>) => new Set(Object.keys(st).filter((id) => st[id] === 'extra'));
      const result: Reconciliation = { concepts: {}, propositions: {}, notes: {} };

      // Step 1: concepts.
      const concepts = await reconcileConcepts(this.llm, own, ref, extra(base.nodeStatus), new Set(base.missingNodes));
      for (const [o, m] of concepts) {
        result.concepts[o] = m.ref;
        if (m.reason) result.notes[o] = m.reason;
      }
      // Step 2: propositions still unmatched once those concepts count as the same.
      const after = compareMaps(own, ref, { ...exact, matching: 'llm' }, result);
      const props = await reconcilePropositions(this.llm, own, ref, extra(after.edgeStatus), new Set(after.missingEdges));
      for (const [o, m] of props) {
        result.propositions[o] = m.ref;
        if (m.reason) result.notes[o] = m.reason;
      }
      if (!concepts.size && !props.size) this.notify(t('The model found no further matches.'));
      this.llmMatch = { refId, key, result, rejected: [] };
      if (!Object.keys(result.concepts).length && !Object.keys(result.propositions).length) {
        this.notify(t('The model found no additional matches.'));
      }
    } catch (e) {
      this.llmError = (e as Error).message;
    } finally {
      this.llmBusy = false;
    }
  }

  rejectLlmMatch(ownId: string) {
    if (this.llmMatch) this.llmMatch = { ...this.llmMatch, rejected: [...this.llmMatch.rejected, ownId] };
  }

  // --- Replay of how the map changed ------------------------------------------------
  /** Label of a replay step. */
  stepLabel(k: ReplayKey, short = false) {
    if (k === 'now') return t('Now');
    // Show seconds when another step falls in the same minute.
    const sameMinute = (this.replay?.keys ?? []).some((o) => o !== k && o !== 'now' && Math.floor(o / 60000) === Math.floor(k / 60000));
    const time: Intl.DateTimeFormatOptions = { hour: '2-digit', minute: '2-digit', ...(sameMinute ? { second: '2-digit' } : {}) };
    return fmtDate(k, short ? { month: 'short', day: 'numeric', ...time } : { year: 'numeric', month: 'short', day: 'numeric', ...time });
  }

  /** Name of a saved version, in the interface language. */
  versionLabel(v: db.Version) {
    return `${tn(v.map.nodes.length, '{n} concept', '{n} concepts')}, ${tn(v.map.edges.length, '{n} link', '{n} links')}`;
  }

  /** Start (or change) a replay through these steps, e.g. [version.at, 'now']. */
  async startReplay(keys: ReplayKey[]) {
    if (!this.current) return;
    if (!this.replayData) {
      await this.flush();
      if (!this.current) return;
      this.replayData = { frames: [], now: fromMap(this.current), saved: { nodes: this.nodes, edges: this.edges } };
      this.editingId = null;
    }
    this.pauseReplay();
    const d = this.replayData;
    const sorted = [...new Set(keys)]
      .filter((k) => k === 'now' || this.versions.some((v) => v.at === k))
      .sort((a, b) => (a === 'now' ? Infinity : a) - (b === 'now' ? Infinity : b));
    if (sorted.length < 2) {
      this.notify(t('Choose at least two steps to replay.'));
      if (!this.replay) this.endReplay();
      return;
    }
    d.frames = sorted.map((k) => (k === 'now' ? d.now : fromMap($state.snapshot(this.versions.find((v) => v.at === k)!.map))));
    const counts = d.frames.slice(1).map((to, i) => diffCounts(d.frames[i], to));
    this.replay = { keys: sorted, t: 0, playing: false, counts };
    this.renderReplay(0);
    this.fitReplay();
    setTimeout(() => this.playReplay(), 500);
  }

  /** Index of the step pair shown at t, and the progress within it. */
  replaySegment(t = this.replay?.t ?? 0) {
    const n = Math.max(1, (this.replay?.keys.length ?? 2) - 1);
    const seg = Math.max(0, Math.min(n - 1, Math.floor(t * n)));
    return { seg, local: t * n - seg, n };
  }

  playReplay() {
    const r = this.replay;
    if (!r || r.playing) return;
    if (r.t >= 1) this.setReplayT(0);
    this.animateReplay(1, 4000); // 4 s per step
  }

  /** Animate to the next (+1) or previous (-1) step. */
  stepReplay(dir: 1 | -1) {
    const r = this.replay;
    if (!r) return;
    const n = r.keys.length - 1;
    const pos = r.t * n;
    const target = dir > 0 ? Math.floor(pos + 1e-6) + 1 : Math.ceil(pos - 1e-6) - 1;
    this.animateReplay(Math.min(1, Math.max(0, target / n)), 1500);
  }

  /** Move t to the target at msPerStep for each whole step. */
  private animateReplay(target: number, msPerStep: number) {
    const r = this.replay;
    if (!r) return;
    this.pauseReplay();
    if (Math.abs(target - r.t) < 1e-6) return;
    r.playing = true;
    const rate = (r.keys.length - 1) / msPerStep; // t per ms
    const dir = Math.sign(target - r.t);
    let last = performance.now();
    const step = (now: number) => {
      const cur = this.replay;
      if (!cur?.playing) return;
      const dt = Math.max(0, now - last) * rate;
      last = Math.max(last, now);
      const t = dir > 0 ? Math.min(target, cur.t + dt) : Math.max(target, cur.t - dt);
      this.setReplayT(t);
      if (t === target) cur.playing = false;
      else this.raf = requestAnimationFrame(step);
    };
    this.raf = requestAnimationFrame(step);
  }

  pauseReplay() {
    cancelAnimationFrame(this.raf);
    if (this.replay) this.replay.playing = false;
  }

  setReplayT(t: number) {
    if (!this.replay) return;
    this.replay.t = Math.min(1, Math.max(0, t));
    this.renderReplay(this.replay.t);
  }

  /** End the replay; the map comes back exactly as it was. */
  endReplay(restore = true) {
    cancelAnimationFrame(this.raf);
    if (!this.replay && !this.replayData) return;
    if (restore && this.replayData) {
      this.nodes = this.replayData.saved.nodes;
      this.edges = this.replayData.saved.edges;
    }
    this.replay = null;
    this.replayData = null;
    this.replayFade = {};
  }

  /** Fit the view to every step, so nothing moves out of sight. */
  private fitReplay() {
    const frames = this.replayData?.frames ?? [];
    let x0 = Infinity, y0 = Infinity, x1 = -Infinity, y1 = -Infinity;
    for (const f of frames)
      for (const n of f.nodes) {
        x0 = Math.min(x0, n.position.x);
        y0 = Math.min(y0, n.position.y);
        x1 = Math.max(x1, n.position.x + (n.width ?? 150));
        y1 = Math.max(y1, n.position.y + (n.height ?? 44));
      }
    if (!isFinite(x0)) return;
    setTimeout(() => this.flow?.fitBounds({ x: x0, y: y0 - 60, width: x1 - x0, height: y1 - y0 + 60 }, { padding: 0.12, duration: 300 }), 60);
  }

  /**
   * One frame between two steps: removed elements fade out first, then
   * concepts move and change, then new elements fade in.
   */
  private renderReplay(t: number) {
    const d = this.replayData;
    if (!d || d.frames.length < 2) return;
    const { seg, local } = this.replaySegment(t);
    const from = d.frames[seg];
    const to = d.frames[seg + 1];
    const out = 1 - phase(local, 0, 0.3);
    const move = phase(local, 0.2, 0.8);
    const fadeIn = phase(local, 0.7, 1);
    const late = local >= 0.5;
    const fade: Record<string, { alpha: number; kind: ReplayKind }> = {};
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
    this.replayFade = fade;
    this.nodes = nodes;
    this.edges = edges;
  }

  // --- Undo / redo -----------------------------------------------------------------
  recordHistory(s: string) {
    if (s === this.lastSnap) return;
    if (this.lastSnap) {
      this.past.push(this.lastSnap);
      if (this.past.length > 100) this.past.shift();
      this.future = [];
    }
    this.lastSnap = s;
  }
  private restoreSnap(s: string) {
    const [ns, es] = JSON.parse(s) as [[string, number, number, number | undefined, number | undefined, ConceptData][], [string, string, string, LinkData][]];
    const ghostsN = this.nodes.filter((n) => n.type === 'ghost');
    const ghostsE = this.edges.filter((e) => e.type === 'ghostLink');
    const concepts: ConceptNode[] = ns.map(([id, x, y, width, height, data]) => ({ id, type: 'concept', position: { x, y }, ...(width ? { width } : {}), ...(height ? { height } : {}), data }));
    const ids = new Set(concepts.map((n) => n.id));
    this.nodes = [...concepts, ...ghostsN];
    this.edges = [
      ...es.map(([id, source, target, data]): LinkEdge => ({ id, type: 'link', source, target, data })),
      ...ghostsE.filter((e) => (isGhost(e.source) || ids.has(e.source)) && (isGhost(e.target) || ids.has(e.target))),
    ];
  }
  undo() {
    const s = this.past.pop();
    if (!s) return;
    this.future.push(this.lastSnap);
    this.lastSnap = s;
    this.restoreSnap(s);
  }
  redo() {
    const s = this.future.pop();
    if (!s) return;
    this.past.push(this.lastSnap);
    this.lastSnap = s;
    this.restoreSnap(s);
  }

  // --- Editing ---------------------------------------------------------------------
  updateNodes(ids: string[], patch: Partial<ConceptData>) {
    const set = new Set(ids);
    this.nodes = this.nodes.map((n) => (set.has(n.id) && n.type === 'concept' ? { ...n, data: { ...n.data, ...patch } } : n));
  }
  updateEdges(ids: string[], patch: Partial<LinkData>) {
    const set = new Set(ids);
    this.edges = this.edges.map((e) => (set.has(e.id) && e.type === 'link' ? { ...e, data: { ...e.data!, ...patch } } : e));
  }

  addNodeAt(pos: { x: number; y: number }) {
    if (!this.meta || this.replay) return;
    const n: ConceptNode = { ...makeNode('', { x: pos.x - 60, y: pos.y - 22 }), selected: true };
    this.nodes = [...this.nodes.map((x) => (x.selected ? { ...x, selected: false } : x)), n];
    this.edges = this.edges.map((e) => (e.selected ? { ...e, selected: false } : e));
    this.editingId = n.id;
  }

  /** Adds a link and opens its linking phrase for editing. */
  connect(source: string, target: string) {
    const e = this.newLink(source, target);
    if (e) this.edges = [...this.edges, e];
  }

  /**
   * The link Svelte Flow should add when two handles are connected
   * (`onbeforeconnect`); without it the library adds a plain default edge.
   */
  newLink(source: string, target: string): LinkEdge | null {
    if (isGhost(source) || isGhost(target)) return null;
    const e = makeEdge(source, target);
    this.editingId = e.id;
    return e;
  }

  addLinkedNode(source: string, pos: { x: number; y: number }) {
    const n = makeNode('', { x: pos.x - 60, y: pos.y - 22 });
    this.nodes = [...this.nodes, n];
    this.edges = [...this.edges, makeEdge(source, n.id)];
    this.editingId = n.id;
  }

  async setImage(ids: string[], file: File) {
    try {
      const image = await loadImage(file);
      this.nodes = this.nodes.map((n) =>
        ids.includes(n.id) && n.type === 'concept'
          ? { ...n, width: n.width ?? 160, height: n.height ?? 130, data: { ...n.data, image, imageMode: n.data.imageMode ?? 'caption' } }
          : n,
      );
    } catch {
      this.notify(t('Could not read this image.'));
    }
  }

  copy() {
    const sel = this.selectedNodes;
    const ids = new Set(sel.map((n) => n.id));
    this.clipboard = { nodes: sel, edges: this.links.filter((e) => ids.has(e.source) && ids.has(e.target)) };
  }
  paste() {
    const c = this.clipboard;
    if (!c?.nodes.length) return;
    const idMap = new Map(c.nodes.map((n) => [n.id, uid('n')]));
    const newNodes = c.nodes.map((n) => ({ ...n, id: idMap.get(n.id)!, position: { x: n.position.x + 40, y: n.position.y + 40 }, selected: true }));
    const newEdges = c.edges.map((e) => ({ ...e, id: uid('e'), source: idMap.get(e.source)!, target: idMap.get(e.target)!, selected: false }));
    this.nodes = [...this.nodes.map((n) => (n.selected ? { ...n, selected: false } : n)), ...newNodes];
    this.edges = [...this.edges, ...newEdges];
    this.clipboard = { nodes: newNodes, edges: newEdges };
  }

  async autoLayout(kind: LayoutKind) {
    const pos = await computeLayout(
      kind,
      this.concepts.map((n) => ({ id: n.id, w: n.measured?.width ?? estimateSize(n.data).w, h: n.measured?.height ?? estimateSize(n.data).h })),
      this.links.map((e) => ({ id: e.id, source: e.source, target: e.target, label: e.data!.label })),
    );
    this.nodes = this.concepts.map((n) => ({ ...n, position: pos.get(n.id) ?? n.position }));
    this.edges = this.links;
    this.fit(50);
  }

  /** Selects a concept or link (also suggestions) and zooms to it. */
  focusElement(id: string) {
    const e = this.edges.find((x) => x.id === id);
    const ids = e ? [e.source, e.target] : [id];
    this.nodes = this.nodes.map((n) => ({ ...n, selected: !e && n.id === id }));
    this.edges = this.edges.map((x) => ({ ...x, selected: x.id === id }));
    this.flow?.fitView({ nodes: ids.map((i) => ({ id: i })), duration: 400, maxZoom: 1.3, padding: 0.4 });
  }

  /**
   * Shows an element of the reference map on the canvas: the matching own
   * concept if there is one, otherwise its dashed suggestion (shown first if
   * needed, even if it was dismissed before).
   */
  focusReference(kind: 'node' | 'edge', refId: string) {
    const cmp = this.comparison;
    const ref = this.refMap;
    if (!cmp || !ref) return;
    if (kind === 'node') {
      const own = Object.entries(cmp.matchedTo).find(([, r]) => r === refId)?.[0];
      if (own) return this.focusElement(own);
    }
    const ghostId = kind === 'node' ? `ghost-c-${refId}` : `ghost-ce-${refId}`;
    const exists = this.nodes.some((n) => n.id === ghostId) || this.edges.some((e) => e.id === ghostId);
    if (!exists) {
      this.dismissed.delete(ghostId);
      if (kind === 'edge') {
        const e = ref.edges.find((x) => x.id === refId);
        if (e) [e.source, e.target].forEach((n) => this.dismissed.delete(`ghost-c-${n}`));
      }
      this.showMissing(false);
    }
    // New suggestions must be measured before the view can fit them.
    setTimeout(() => this.focusElement(ghostId), exists ? 0 : 80);
  }

  // --- Suggestions (ghost elements) --------------------------------------------------
  /** Free spot around an anchor (several angles/distances), else a row below the map. */
  private placeNear(anchor: { x: number; y: number } | undefined, i: number, taken: { x: number; y: number }[]) {
    const W = 170;
    const H = 70;
    const boxes = [
      ...this.concepts.map((n) => ({ x: n.position.x, y: n.position.y, w: n.measured?.width ?? 120, h: n.measured?.height ?? 44 })),
      ...taken.map((p) => ({ ...p, w: 140, h: 44 })),
    ];
    const free = (p: { x: number; y: number }) =>
      !boxes.some((b) => p.x < b.x + b.w + 30 && p.x + W > b.x - 30 && p.y < b.y + b.h + 20 && p.y + H > b.y - 20);
    if (anchor) {
      for (const r of [190, 260, 340, 430]) {
        for (let k = 0; k < 12; k++) {
          const a = Math.PI / 2 + (k % 2 ? 1 : -1) * Math.ceil(k / 2) * (Math.PI / 6);
          const p = { x: anchor.x + Math.cos(a) * r * 1.3, y: anchor.y + Math.sin(a) * r * 0.8 };
          if (free(p)) return p;
        }
      }
    }
    const maxY = Math.max(0, ...this.concepts.map((n) => n.position.y + (n.measured?.height ?? 50)));
    const minX = Math.min(0, ...this.concepts.map((n) => n.position.x));
    return { x: minX + (i % 5) * 200, y: maxY + 120 + Math.floor(i / 5) * 90 };
  }

  private setGhosts(origin: GhostData['origin'], gn: GhostNode[], ge: GhostEdge[]) {
    const keepN = this.nodes.filter((n) => !(n.type === 'ghost' && n.data.origin === origin));
    const keepIds = new Set(keepN.map((n) => n.id));
    this.nodes = [...keepN, ...gn];
    this.edges = [
      ...this.edges.filter((e) => !(e.type === 'ghostLink' && e.data?.origin === origin) && (!isGhost(e.source) || keepIds.has(e.source)) && (!isGhost(e.target) || keepIds.has(e.target))),
      ...ge,
    ];
  }

  clearGhosts() {
    this.showingMissing = false;
    this.relabels = {};
    this.nodes = this.concepts;
    this.edges = this.links;
  }

  /**
   * Shows the reference elements missing from the map as dashed suggestions.
   * Called again whenever the comparison changes (e.g. matching settings), so
   * the suggestions stay in sync; existing suggestions keep their position.
   */
  showMissing(fit = true) {
    const cmp = this.comparison;
    const ref = this.refMap;
    if (!cmp || !ref) return;
    this.showingMissing = true;
    if (fit) this.dismissed.clear(); // explicit "Show on map" brings everything back
    const previous = new Map(this.nodes.filter((n) => n.type === 'ghost').map((n) => [n.id, n.position]));
    const ownOf = new Map<string, string>();
    for (const [own, r] of Object.entries(cmp.matchedTo)) if (!ownOf.has(r)) ownOf.set(r, own);
    const pos = new Map(this.concepts.map((n) => [n.id, n.position]));
    const gn: GhostNode[] = [];
    const taken: { x: number; y: number }[] = [];
    // Place suggestions attached to existing concepts first, so chains of
    // missing concepts can anchor on each other.
    const pending = [...cmp.missingNodes];
    const linkTo = (rid: string) => ref.edges.find((e) => (e.source === rid && ownOf.has(e.target)) || (e.target === rid && ownOf.has(e.source)));
    while (pending.length) {
      const idx = pending.findIndex((rid) => linkTo(rid));
      const rid = pending.splice(idx >= 0 ? idx : 0, 1)[0];
      const link = linkTo(rid);
      const anchor = link ? pos.get(ownOf.get(link.source === rid ? link.target : link.source)!) : undefined;
      const id = `ghost-c-${rid}`;
      if (this.dismissed.has(id)) continue;
      const p = previous.get(id) ?? this.placeNear(anchor, gn.length, taken);
      taken.push(p);
      pos.set(id, p);
      gn.push({ id, type: 'ghost', position: p, data: { label: nodeText(ref.nodes.find((n) => n.id === rid)!.data), origin: 'compare', rationale: 'In the reference map' } });
      ownOf.set(rid, id);
    }
    const ge: GhostEdge[] = [];
    for (const rid of cmp.missingEdges) {
      const e = ref.edges.find((x) => x.id === rid)!;
      const s = ownOf.get(e.source);
      const t = ownOf.get(e.target);
      if (s && t && !this.dismissed.has(`ghost-ce-${rid}`)) ge.push({ id: `ghost-ce-${rid}`, type: 'ghostLink', source: s, target: t, data: { label: e.data.label, origin: 'compare', direction: e.data.direction } });
    }
    this.setGhosts('compare', gn, ge);
    if (fit) this.fit(50);
  }

  private findNode(label?: string) {
    if (!label) return undefined;
    const norm = (s: string) => s.toLowerCase().replace(/\s+/g, ' ').trim();
    const l = norm(label);
    return this.concepts.find((n) => norm(n.data.label) === l)
      ?? this.concepts.find((n) => n.data.label && (norm(n.data.label).includes(l) || l.includes(norm(n.data.label))));
  }
  private findTarget(target: string) {
    const parts = target.split(/\s*(?:->|→|—>|-->)\s*/);
    if (parts.length === 2) {
      const s = this.findNode(parts[0]);
      const t = this.findNode(parts[1]);
      const e = s && t && this.links.find((x) => (x.source === s.id && x.target === t.id) || (x.source === t.id && x.target === s.id));
      if (e) return e.id;
    }
    return this.findNode(target)?.id ?? this.links.find((e) => e.data!.label.toLowerCase() === target.toLowerCase())?.id;
  }

  applySuggestions(list: Suggestion[]) {
    const gn: GhostNode[] = [];
    const ge: GhostEdge[] = [];
    const taken: { x: number; y: number }[] = [];
    const resolved = list.map((s, i): ResolvedSuggestion => {
      const key = uid('s');
      if (s.type === 'add_concept') {
        const anchor = this.findNode(s.connect_to);
        const ghostNode = `ghost-a-${uid('x')}`;
        const p = this.placeNear(anchor?.position, i, taken);
        taken.push(p);
        gn.push({ id: ghostNode, type: 'ghost', position: p, data: { label: s.label, origin: 'assistant', rationale: s.rationale } });
        let ghostEdge: string | undefined;
        if (anchor) {
          ghostEdge = `ghost-ae-${uid('x')}`;
          ge.push({ id: ghostEdge, type: 'ghostLink', source: anchor.id, target: ghostNode, data: { label: s.linking_phrase ?? '', origin: 'assistant', rationale: s.rationale } });
        }
        return { ...s, key, targetId: anchor?.id, ghostNode, ghostEdge };
      }
      if (s.type === 'add_link') {
        const a = this.findNode(s.from);
        const b = this.findNode(s.to);
        if (a && b && a.id !== b.id) {
          const ghostEdge = `ghost-ae-${uid('x')}`;
          ge.push({ id: ghostEdge, type: 'ghostLink', source: a.id, target: b.id, data: { label: s.linking_phrase ?? '', origin: 'assistant', rationale: s.rationale } });
          return { ...s, key, targetId: a.id, ghostEdge };
        }
        return { ...s, key, targetId: a?.id ?? b?.id };
      }
      return { ...s, key, targetId: this.findTarget(s.target) };
    });
    this.setGhosts('assistant', gn, ge);
    const relabels: typeof this.relabels = {};
    for (const r of resolved) {
      if (r.type === 'relabel' && r.targetId) relabels[r.targetId] = { label: r.new_label, rationale: r.rationale };
    }
    this.relabels = relabels;
    this.suggestions = resolved;
    this.dismissedSuggestions = [];
    return resolved;
  }

  /** Where a suggestion card leads on the map: the dashed element if there is one. */
  suggestionTarget(x: ResolvedSuggestion) {
    return x.ghostEdge && x.type === 'add_link' ? x.ghostEdge : (x.ghostNode ?? x.ghostEdge ?? x.targetId);
  }

  acceptSuggestion(x: ResolvedSuggestion) {
    if (x.type === 'relabel' && x.targetId) this.acceptRelabel(x.targetId);
    // Accepting the link also adds a suggested concept it connects to.
    else if (x.ghostEdge && this.edges.some((e) => e.id === x.ghostEdge)) this.acceptGhost(x.ghostEdge);
    else if (x.ghostNode) this.acceptGhost(x.ghostNode);
  }

  dismissSuggestion(x: ResolvedSuggestion) {
    if (x.type === 'relabel' && x.targetId) this.rejectRelabel(x.targetId);
    if (x.ghostNode) this.rejectGhost(x.ghostNode);
    if (x.ghostEdge) this.rejectGhost(x.ghostEdge);
    this.dismissedSuggestions = [...this.dismissedSuggestions, x.key];
  }

  clearSuggestions() {
    this.setGhosts('assistant', [], []);
    this.relabels = {};
    this.suggestions = [];
  }

  /** Sets a concept's or link's text (concepts and links share the id space). */
  setLabel(id: string, label: string) {
    if (this.links.some((e) => e.id === id)) this.updateEdges([id], { label });
    else this.updateNodes([id], { label });
  }

  acceptRelabel(id: string) {
    const p = this.relabels[id];
    if (p) this.setLabel(id, p.label);
    this.rejectRelabel(id);
  }

  rejectRelabel(id: string) {
    const { [id]: _, ...rest } = this.relabels;
    this.relabels = rest;
  }

  /**
   * Renames own concepts (and LLM-matched linking phrases) to the wording of
   * the reference map they were matched to. One undo step for all.
   */
  adoptReference(ids: string[]) {
    const cmp = this.comparison;
    const ref = this.refMap;
    if (!cmp || !ref) return;
    const wasCurrent = !!this.llmMatch && !this.llmStale;
    for (const id of ids) {
      const node = ref.nodes.find((n) => n.id === cmp.matchedTo[id]);
      if (node) { this.updateNodes([id], { label: node.data.label }); continue; }
      const edgeRef = this.llmMatches?.propositions[id];
      const edge = edgeRef && ref.edges.find((e) => e.id === edgeRef);
      if (edge) this.updateEdges([id], { label: edge.data.label });
    }
    // Renaming to the matched wording does not invalidate the LLM result.
    if (wasCurrent && this.llmMatch) this.llmMatch = { ...this.llmMatch, key: this.semanticKey };
  }

  acceptGhost(id: string) {
    const idMap = new Map<string, string>();
    const newNodes: ConceptNode[] = [];
    const newEdges: LinkEdge[] = [];
    const acceptNode = (gid: string) => {
      if (!isGhost(gid)) return gid;
      if (idMap.has(gid)) return idMap.get(gid)!;
      const g = this.nodes.find((x) => x.id === gid) as GhostNode;
      const n = makeNode(g.data.label, g.position);
      newNodes.push(n);
      idMap.set(gid, n.id);
      return n.id;
    };
    const ge = this.edges.find((e): e is GhostEdge => e.id === id && e.type === 'ghostLink');
    if (ge) newEdges.push(makeEdge(acceptNode(ge.source), acceptNode(ge.target), { label: ge.data!.label, direction: ge.data!.direction ?? 'forward' }));
    else acceptNode(id);
    this.nodes = [...this.nodes.filter((n) => !idMap.has(n.id)), ...newNodes];
    this.edges = [
      ...this.edges.filter((e) => e.id !== id).map((e) => (idMap.has(e.source) || idMap.has(e.target) ? { ...e, source: idMap.get(e.source) ?? e.source, target: idMap.get(e.target) ?? e.target } : e)),
      ...newEdges,
    ];
  }

  rejectGhost(id: string) {
    this.dismissed.add(id);
    this.nodes = this.nodes.filter((n) => n.id !== id);
    this.edges = this.edges.filter((e) => e.id !== id && e.source !== id && e.target !== id);
  }

  // --- Export --------------------------------------------------------------------------
  async exportAs(kind: 'png' | 'svg' | 'json' | 'csv' | 'cxl') {
    const m = this.current;
    if (!m) return;
    const name = safeName(m.title);
    if (kind === 'json') return download(`${name}.cmap.json`, toJson(m), 'application/json');
    if (kind === 'csv') return download(`${name}.csv`, toCsv(m), 'text/csv');
    if (kind === 'cxl') {
      const sizes = new Map(this.concepts.map((n) => [n.id, { w: n.measured?.width ?? 120, h: n.measured?.height ?? 40 }]));
      return download(`${name}.cxl`, toCxl(m, sizes), 'application/xml');
    }
    if (!this.concepts.length || !this.flow) return this.notify(t('The map is empty.'));
    const b = this.flow.getNodesBounds(this.concepts);
    const pad = 90;
    const width = Math.ceil(b.width + pad * 2);
    const height = Math.ceil(b.height + pad * 2);
    const el = document.querySelector<HTMLElement>('.svelte-flow__viewport')!;
    const opts = {
      backgroundColor: CANVAS_STYLES[this.canvasStyle].exportBg,
      width,
      height,
      style: { width: `${width}px`, height: `${height}px`, transform: `translate(${pad - b.x}px, ${pad - b.y}px) scale(1)` },
      filter: (n: HTMLElement) => !(n.classList && ['svelte-flow__handle', 'svelte-flow__resize-control', 'ghost', 'ghost-label'].some((c) => n.classList.contains(c))),
    };
    this.editingId = null;
    const url = kind === 'png' ? await toPng(el, { ...opts, pixelRatio: 2 }) : await toSvg(el, opts);
    download(`${name}.${kind}`, await (await fetch(url)).blob());
  }

  setLlm(s: LlmSettings) {
    const endpointChanged = s.baseUrl !== this.llm.baseUrl || s.apiKey !== this.llm.apiKey;
    this.llm = s;
    db.saveSettings(s);
    if (endpointChanged) this.refreshModels();
  }

  /** Asks the LLM server which models are installed. */
  async refreshModels() {
    this.modelStatus = 'checking';
    const settings = this.llm;
    try {
      const models = await listModels(settings);
      if (settings !== this.llm) return; // settings changed meanwhile
      this.models = models;
      this.modelStatus = 'ok';
      this.modelError = models.length ? '' : t('Connected, but no models are installed. Run e.g. “ollama pull qwen3:8b”.');
      // Pick an installed model if the configured one is not available.
      if (models.length && !models.includes(this.llm.model)) {
        this.llm = { ...this.llm, model: models[0] };
        db.saveSettings(this.llm);
      }
    } catch (e) {
      if (settings !== this.llm) return;
      this.models = null;
      this.modelStatus = 'error';
      const msg = (e as Error).message;
      this.modelError = !/fetch|network|timeout|load failed|404|502|503|504|500/i.test(msg)
        ? msg
        : HAS_PROXY || !settings.baseUrl.startsWith(LOCAL_OLLAMA.slice(0, 22))
          ? t('No language model reachable at {url}. Is Ollama running?', { url: settings.baseUrl })
          : t('No language model found on this computer. The assistant needs Ollama, started so that this site may use it: {cmd}', { cmd: `OLLAMA_ORIGINS=${location.origin} ollama serve` });
    }
  }
}

export const app = new Workspace();
