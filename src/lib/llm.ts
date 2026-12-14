import type { ConceptMap } from './model';
import { nodeText } from './model';
import { t } from './i18n.svelte';
import { compareMaps, type CompareOptions } from './analysis';

// ---------------------------------------------------------------------------
// LLM client for any OpenAI-compatible endpoint (Ollama, vLLM, llama.cpp,
// a Swiss-hosted provider, …). In development requests go to /llm, which the
// Vite dev server proxies to LLM_TARGET (default http://localhost:11434 =
// Ollama). The published app (static hosting, no proxy) talks to Ollama on the
// visitor's own computer directly; Ollama must allow the site's origin
// (OLLAMA_ORIGINS). Either way nothing leaves the machine.
// ---------------------------------------------------------------------------

export type LlmSettings = {
  baseUrl: string;
  model: string;
  apiKey: string;
  style: 'socratic' | 'direct';
  /** Let reasoning models (Qwen3, …) think before answering: more careful, much slower. */
  thinking: boolean;
};

/**
 * Settings of the deployment, from config.js next to index.html (see public/config.js;
 * the Docker image writes it from environment variables). Read when the app starts.
 */
export type SiteConfig = {
  llm?: {
    /** Endpoint the browser uses, e.g. '/llm/v1' (forwarded by the web server). */
    baseUrl?: string;
    /** Model to use. */
    model?: string;
    /** Users cannot change endpoint, API key and model. */
    locked?: boolean;
  };
};
const SITE: SiteConfig = (typeof window !== 'undefined' && (window as { CONCEPTMAPPR_CONFIG?: SiteConfig }).CONCEPTMAPPR_CONFIG) || {};
const SITE_LLM = SITE.llm ?? {};

/** Ollama on the visitor's own computer, for the published app. */
export const LOCAL_OLLAMA = 'http://localhost:11434/v1';
/** True when the /llm proxy of the dev server is there. */
export const HAS_PROXY = import.meta.env.DEV;
/** The site provides the language model (dev proxy or a configured server), not the visitor's computer. */
export const SITE_PROVIDES_LLM = HAS_PROXY || !!SITE_LLM.baseUrl;
/** Endpoint and model are set by the deployment and cannot be changed. */
export const LLM_LOCKED = !!SITE_LLM.locked;

export const DEFAULT_LLM: LlmSettings = {
  baseUrl: SITE_LLM.baseUrl || (HAS_PROXY ? '/llm/v1' : LOCAL_OLLAMA),
  model: SITE_LLM.model || 'llama3.1:8b',
  apiKey: '',
  style: 'socratic',
  thinking: false,
};

/**
 * The saved settings as far as they can be used here: the deployment's endpoint and model
 * when they are locked; otherwise no path of a proxy that is not there (e.g. the dev proxy).
 */
export function usableSettings(s: LlmSettings): LlmSettings {
  if (LLM_LOCKED) return { ...s, baseUrl: DEFAULT_LLM.baseUrl, model: DEFAULT_LLM.model, apiKey: '' };
  return !SITE_PROVIDES_LLM && s.baseUrl.startsWith('/') ? { ...s, baseUrl: LOCAL_OLLAMA } : s;
}

export type ChatMessage = { role: 'system' | 'user' | 'assistant'; content: string };

/** Compact text form of a map: concepts plus propositions. */
export function describeMap(m: Pick<ConceptMap, 'title' | 'focusQuestion' | 'nodes' | 'edges'>): string {
  const label = new Map(m.nodes.map((n) => [n.id, nodeText(n.data)]));
  const used = new Set(m.edges.flatMap((e) => [e.source, e.target]));
  const arrow = { none: '---', forward: '-->', both: '<->' } as const;
  const props = m.edges.map(
    (e) => `- "${label.get(e.source)}" ${arrow[e.data.direction]}[${e.data.label || 'no linking phrase'}]${arrow[e.data.direction]} "${label.get(e.target)}"`,
  );
  const isolated = m.nodes.filter((n) => !used.has(n.id)).map((n) => `"${nodeText(n.data)}"`);
  return [
    `Title: ${m.title}`,
    `Focus question: ${m.focusQuestion || '(none given)'}`,
    `Concepts (${m.nodes.length}): ${m.nodes.map((n) => `"${nodeText(n.data)}"`).join(', ')}`,
    `Propositions (${m.edges.length}):`,
    ...props,
    isolated.length ? `Unconnected concepts: ${isolated.join(', ')}` : '',
  ].filter(Boolean).join('\n');
}

export function systemPrompt(s: LlmSettings, map: string, reference?: string): string {
  return [
    'You are a tutor helping a learner improve a concept map. A concept map consists of concepts (nodes) and propositions: two concepts joined by a linking phrase that should form a meaningful sentence ("Plants — produce → Oxygen").',
    'Judge content correctness, clarity of linking phrases (avoid vague ones like "is related to"), structure (hierarchy, cross-links between areas, unconnected concepts) and relevance to the focus question.',
    s.style === 'socratic'
      ? 'Coach in a Socratic way: point to what to look at and ask guiding questions rather than giving the full solution. Be brief and encouraging.'
      : 'Give direct, concrete feedback. Be brief and specific; refer to concepts by their exact label.',
    'Answer in the language the map is written in. Use short paragraphs or bullet points.',
    reference
      ? 'A reference (expert) map is provided. Use it as ground truth but do not simply reveal it; never claim something is wrong only because it is absent from the reference.'
      : 'If you are unsure whether a proposition is correct, say so instead of guessing.',
    `\n## Learner map\n${map}`,
    reference ? `\n## Reference map\n${reference}` : '',
  ].join('\n');
}

/**
 * Reasoning effort when thinking is off: none (about 10× faster with Qwen3 on
 * Ollama). gpt-oss always reasons and only knows low, medium and high: low.
 */
export const quickEffort = (model: string) => (/gpt-oss/i.test(model) ? 'low' : 'none');

/**
 * POSTs a chat completion. Unless thinking is enabled, asks reasoning models
 * to skip it, or keep it short (see quickEffort). Servers that reject the
 * option get the request again without it.
 */
async function complete(s: LlmSettings, body: Record<string, unknown>, signal?: AbortSignal): Promise<Response> {
  const url = `${s.baseUrl.replace(/\/$/, '')}/chat/completions`;
  const send = (b: Record<string, unknown>) => fetch(url, { method: 'POST', headers: headers(s), body: JSON.stringify(b), signal });
  if (s.thinking) return send(body);
  const res = await send({ ...body, reasoning_effort: quickEffort(String(body.model ?? s.model)) });
  return res.status === 400 || res.status === 422 ? send(body) : res;
}

function headers(s: LlmSettings) {
  return { 'Content-Type': 'application/json', ...(s.apiKey ? { Authorization: `Bearer ${s.apiKey}` } : {}) };
}

/** Models offered by the endpoint (OpenAI-compatible GET /models; Ollama, vLLM, …). */
/** What to tell people when the model list could not be loaded: the server's message, or how to start Ollama. */
export function modelErrorMessage(msg: string, s: LlmSettings): string {
  if (!/fetch|network|timeout|load failed|404|502|503|504|500/i.test(msg)) return msg;
  if (LLM_LOCKED) return t('The language model of this site is not reachable at the moment. Please try again later or tell the people who run the site.');
  return SITE_PROVIDES_LLM || !s.baseUrl.startsWith(LOCAL_OLLAMA.slice(0, 22))
    ? t('No language model reachable at {url}. Is Ollama running?', { url: s.baseUrl })
    : t('No language model found on this computer. The assistant needs Ollama, started so that this site may use it: {cmd}', { cmd: `OLLAMA_ORIGINS=${location.origin} ollama serve` });
}

export async function listModels(s: LlmSettings): Promise<string[]> {
  const res = await fetch(`${s.baseUrl.replace(/\/$/, '')}/models`, { headers: headers(s), signal: AbortSignal.timeout(5000) });
  if (!res.ok) throw new Error(t('The server answered {status}.', { status: res.status }));
  const json = await res.json();
  return ((json.data ?? []) as { id: string }[]).map((m) => m.id).sort((a, b) => a.localeCompare(b));
}

/** Streams a chat completion, calling onToken for each chunk of text. */
export async function streamChat(
  s: LlmSettings,
  messages: ChatMessage[],
  onToken: (t: string) => void,
  signal?: AbortSignal,
): Promise<string> {
  const res = await complete(s, { model: s.model, messages, stream: true, temperature: 0.3 }, signal);
  if (!res.ok || !res.body) throw new Error(`${t('The language model request failed ({status}).', { status: res.status })} ${await res.text().catch(() => '')}`);
  const reader = res.body.getReader();
  const decoder = new TextDecoder();
  let buffer = '';
  let full = '';
  for (;;) {
    const { done, value } = await reader.read();
    if (done) break;
    buffer += decoder.decode(value, { stream: true });
    const lines = buffer.split('\n');
    buffer = lines.pop() ?? '';
    for (const line of lines) {
      const data = line.replace(/^data:\s*/, '').trim();
      if (!data || data === '[DONE]' || !line.startsWith('data:')) continue;
      try {
        const t = JSON.parse(data).choices?.[0]?.delta?.content;
        if (t) { full += t; onToken(t); }
      } catch { /* partial line */ }
    }
  }
  return full;
}

// ---------------------------------------------------------------------------
// Structured suggestions, shown as "ghost" elements the learner can accept.
// Concepts are referenced by label — small models handle that more reliably
// than ids.
// ---------------------------------------------------------------------------

export type Suggestion =
  | { type: 'add_concept'; label: string; connect_to?: string; linking_phrase?: string; rationale: string }
  | { type: 'add_link'; from: string; to: string; linking_phrase: string; rationale: string }
  | { type: 'relabel'; target: string; new_label: string; rationale: string }
  | { type: 'flag'; target: string; rationale: string };

const SUGGESTION_SCHEMA = {
  type: 'object',
  properties: {
    suggestions: {
      type: 'array',
      maxItems: 8,
      items: {
        type: 'object',
        properties: {
          type: { type: 'string', enum: ['add_concept', 'add_link', 'relabel', 'flag'] },
          label: { type: 'string', description: 'add_concept: label of the new concept' },
          connect_to: { type: 'string', description: 'add_concept: existing concept to connect the new one to' },
          from: { type: 'string', description: 'add_link: existing source concept' },
          to: { type: 'string', description: 'add_link: existing target concept' },
          linking_phrase: { type: 'string' },
          target: { type: 'string', description: 'relabel/flag: exact label of an existing concept, or "Source -> Target" for a proposition' },
          new_label: { type: 'string' },
          rationale: { type: 'string', description: 'one short sentence' },
        },
        required: ['type', 'rationale'],
      },
    },
  },
  required: ['suggestions'],
};

export async function suggest(s: LlmSettings, system: string, focus?: string): Promise<Suggestion[]> {
  const instruction = [
    'Suggest up to 6 concrete improvements to the learner map as JSON matching the schema.',
    'Types: add_concept (an important missing concept, connected to an existing one), add_link (a missing proposition between two EXISTING concepts), relabel (a concept or linking phrase that is wrong or vague), flag (a proposition that seems incorrect).',
    'Use the exact labels of existing concepts. Keep each rationale to one sentence.',
    focus ? `Focus on: ${focus}` : '',
    'Respond with JSON only.',
  ].join('\n');
  const res = await complete(s, {
    model: s.model,
    temperature: 0.2,
    messages: [
      { role: 'system', content: system },
      { role: 'user', content: instruction },
    ],
    response_format: { type: 'json_schema', json_schema: { name: 'suggestions', schema: SUGGESTION_SCHEMA } },
  });
  if (!res.ok) throw new Error(`${t('The language model request failed ({status}).', { status: res.status })} ${await res.text().catch(() => '')}`);
  const content: string = (await res.json()).choices?.[0]?.message?.content ?? '';
  return parseSuggestions(content);
}

export function parseSuggestions(content: string): Suggestion[] {
  const start = content.indexOf('{');
  const end = content.lastIndexOf('}');
  if (start < 0 || end < 0) throw new Error(t('The model did not return JSON.'));
  const parsed = JSON.parse(content.slice(start, end + 1));
  const list: Record<string, string>[] = Array.isArray(parsed.suggestions) ? parsed.suggestions : [];
  return list.filter((x) => {
    switch (x.type) {
      case 'add_concept': return !!x.label;
      case 'add_link': return !!x.from && !!x.to;
      case 'relabel': return !!x.target && !!x.new_label;
      case 'flag': return !!x.target;
      default: return false;
    }
  }) as unknown as Suggestion[];
}

// ---------------------------------------------------------------------------
// LLM-based matching: the model reconciles concepts and propositions of two
// maps that mean the same thing but are worded differently (synonyms,
// paraphrases, translations, singular/plural, typos).
// ---------------------------------------------------------------------------

type MapLike = Pick<ConceptMap, 'nodes' | 'edges'>;
type Item = { id: string; text: string };

/**
 * Asks the model, for every learner item, which reference item means the same
 * (or NONE). The answer schema only allows the given texts, so small models
 * can neither skip items nor invent references. Returns learner id ->
 * { reference id, reason }, each reference used at most once.
 */
async function choose(s: LlmSettings, what: string, learner: Item[], reference: Item[]) {
  const out = new Map<string, { ref: string; reason?: string }>();
  if (!learner.length || !reference.length) return out;
  // Make texts unique so they can serve as keys.
  const uniq = (items: Item[]) => {
    const seen = new Map<string, number>();
    return items.map((it) => {
      const n = (seen.get(it.text) ?? 0) + 1;
      seen.set(it.text, n);
      return { ...it, text: n > 1 ? `${it.text} (${n})` : it.text };
    });
  };
  const L = uniq(learner);
  const R = uniq(reference);
  const schema = {
    type: 'object',
    properties: {
      matches: {
        type: 'array',
        minItems: L.length,
        maxItems: L.length,
        items: {
          type: 'object',
          properties: {
            learner: { type: 'string', enum: L.map((x) => x.text) },
            reference: { type: 'string', enum: [...R.map((x) => x.text), 'NONE'] },
            reason: { type: 'string' },
          },
          required: ['learner', 'reference'],
        },
      },
    },
    required: ['matches'],
  };
  const prompt = [
    `Two concept maps describe the same topic. For EACH learner ${what} below, pick the reference ${what} that means the same thing, or NONE.`,
    `Same meaning includes synonyms, paraphrases, translations, singular/plural, abbreviations and typos. A ${what} that is only related, broader, narrower or a cause/effect of another is NOT the same: answer NONE.`,
    'Use each reference at most once. Give a very short reason.',
    '',
    `LEARNER ${what}s (answer one entry for each, in this order):`,
    ...L.map((x) => `- ${x.text}`),
    '',
    `REFERENCE ${what}s:`,
    ...R.map((x) => `- ${x.text}`),
    '',
    'Answer with JSON only: {"matches":[{"learner":"…","reference":"… or NONE","reason":"…"}]}',
  ].join('\n');

  const res = await complete(s, {
    model: s.model,
    temperature: 0,
    messages: [{ role: 'user', content: prompt }],
    response_format: { type: 'json_schema', json_schema: { name: 'matches', schema } },
  });
  if (!res.ok) throw new Error(`${t('The language model request failed ({status}).', { status: res.status })} ${await res.text().catch(() => '')}`);
  const content: string = (await res.json()).choices?.[0]?.message?.content ?? '';
  const a = content.indexOf('{');
  const b = content.lastIndexOf('}');
  if (a < 0 || b < 0) throw new Error(t('The model did not return JSON.'));
  const parsed = JSON.parse(content.slice(a, b + 1)) as { matches?: { learner?: string; reference?: string; reason?: string }[] };
  const used = new Set<string>();
  for (const m of parsed.matches ?? []) {
    const l = L.find((x) => x.text === m.learner?.trim());
    const r = R.find((x) => x.text === m.reference?.trim());
    if (l && r && !used.has(r.id) && !out.has(l.id)) {
      used.add(r.id);
      out.set(l.id, { ref: r.id, reason: m.reason });
    }
  }
  return out;
}

/**
 * For aggregation: groups concept labels (from many maps) that mean the same.
 * For each label the model names another label of the list with the same
 * meaning, or NONE; labels linked this way form one group. Returns each
 * label's group representative.
 */
export async function groupSynonyms(s: LlmSettings, labels: string[], topic?: string): Promise<Map<string, string>> {
  const L = [...new Set(labels)];
  const schema = {
    type: 'object',
    properties: {
      same: {
        type: 'array',
        minItems: L.length,
        maxItems: L.length,
        items: {
          type: 'object',
          properties: { label: { type: 'string', enum: L }, same_as: { type: 'string', enum: [...L, 'NONE'] } },
          required: ['label', 'same_as'],
        },
      },
    },
    required: ['same'],
  };
  const prompt = [
    `These concept labels come from several learners' concept maps${topic ? ` about: ${topic}` : ''}.`,
    'For EACH label, name another label of the list that means the same concept, or NONE.',
    'Same meaning includes synonyms, paraphrases, translations, singular/plural, abbreviations and typos. A label that is only related, broader, narrower, or a cause/effect of another is NOT the same: answer NONE.',
    '',
    'LABELS (answer one entry for each, in this order):',
    ...L.map((x) => `- ${x}`),
    '',
    'Answer with JSON only: {"same":[{"label":"…","same_as":"… or NONE"}]}',
  ].join('\n');
  const res = await complete(s, {
    model: s.model,
    temperature: 0,
    messages: [{ role: 'user', content: prompt }],
    response_format: { type: 'json_schema', json_schema: { name: 'synonyms', schema } },
  });
  if (!res.ok) throw new Error(`${t('The language model request failed ({status}).', { status: res.status })} ${await res.text().catch(() => '')}`);
  const content: string = (await res.json()).choices?.[0]?.message?.content ?? '';
  const a = content.indexOf('{');
  const b = content.lastIndexOf('}');
  if (a < 0 || b < 0) throw new Error(t('The model did not return JSON.'));
  const parsed = JSON.parse(content.slice(a, b + 1)) as { same?: { label?: string; same_as?: string }[] };
  // Union-find over the pairs the model named.
  const parent = new Map(L.map((x) => [x, x]));
  const find = (x: string): string => (parent.get(x) === x ? x : find(parent.get(x)!));
  for (const p of parsed.same ?? []) {
    const x = p.label?.trim();
    const y = p.same_as?.trim();
    if (x && y && y !== 'NONE' && parent.has(x) && parent.has(y)) parent.set(find(x), find(y));
  }
  return new Map(L.map((x) => [x, find(x)]));
}

const labels = (m: MapLike) => new Map(m.nodes.map((n) => [n.id, nodeText(n.data)]));
const propText = (l: Map<string, string>, e: MapLike['edges'][number]) =>
  `${l.get(e.source)} —[${e.data.label || '…'}]→ ${l.get(e.target)}`;

/** LLM matching, step 1: concepts with the same meaning. */
export async function reconcileConcepts(s: LlmSettings, own: MapLike, ref: MapLike, ownIds: Set<string>, refIds: Set<string>) {
  const ol = labels(own);
  const rl = labels(ref);
  return choose(
    s,
    'concept',
    own.nodes.filter((n) => ownIds.has(n.id)).map((n) => ({ id: n.id, text: ol.get(n.id)! })),
    ref.nodes.filter((n) => refIds.has(n.id)).map((n) => ({ id: n.id, text: rl.get(n.id)! })),
  );
}

/** LLM matching, step 2: propositions that are still unmatched. */
export async function reconcilePropositions(s: LlmSettings, own: MapLike, ref: MapLike, ownIds: Set<string>, refIds: Set<string>) {
  const ol = labels(own);
  const rl = labels(ref);
  return choose(
    s,
    'proposition',
    own.edges.filter((e) => ownIds.has(e.id)).map((e) => ({ id: e.id, text: propText(ol, e) })),
    ref.edges.filter((e) => refIds.has(e.id)).map((e) => ({ id: e.id, text: propText(rl, e) })),
  );
}

export type Reconciliation = {
  concepts: Record<string, string>; // own node id -> reference node id
  propositions: Record<string, string>; // own edge id -> reference edge id
  notes: Record<string, string>; // own id -> short reason
};

/**
 * Asks the model only about what exact matching could not resolve: first the
 * concepts, then the propositions still unmatched once those concepts count
 * as the same.
 */
export async function matchWithLlm(s: LlmSettings, own: MapLike, ref: MapLike, options: CompareOptions): Promise<Reconciliation> {
  const exact = { ...options, matching: 'exact' as const };
  const extra = (st: Record<string, string>) => new Set(Object.keys(st).filter((id) => st[id] === 'extra'));
  const result: Reconciliation = { concepts: {}, propositions: {}, notes: {} };
  const base = compareMaps(own, ref, exact);
  for (const [o, m] of await reconcileConcepts(s, own, ref, extra(base.nodeStatus), new Set(base.missingNodes))) {
    result.concepts[o] = m.ref;
    if (m.reason) result.notes[o] = m.reason;
  }
  const after = compareMaps(own, ref, { ...exact, matching: 'llm' }, result);
  for (const [o, m] of await reconcilePropositions(s, own, ref, extra(after.edgeStatus), new Set(after.missingEdges))) {
    result.propositions[o] = m.ref;
    if (m.reason) result.notes[o] = m.reason;
  }
  return result;
}
