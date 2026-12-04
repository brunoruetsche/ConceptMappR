// Interface language. The English text is the key; de.ts holds the German
// translations (a test checks that every text used in the code has one).
// Missing translations fall back to English.
//
//   t('Save version')                     → "Version speichern"
//   t('Backup of {n} maps', { n: 3 })     → placeholders in braces
//   tn(n, '{n} map', '{n} maps')          → singular / plural
//
// Texts with markup (<b>, <i>, <code>, <br>) are rendered with {@html}; they
// never contain user data.

import { de } from './i18n/de';

export type Lang = 'en' | 'de';
export const LANGS: [Lang, string][] = [
  ['en', 'English'],
  ['de', 'Deutsch'],
];

const KEY = 'conceptmappr:lang';

function initial(): Lang {
  try {
    const saved = localStorage.getItem(KEY);
    if (saved === 'en' || saved === 'de') return saved;
  } catch {
    /* ignore */
  }
  return typeof navigator !== 'undefined' && navigator.language?.toLowerCase().startsWith('de') ? 'de' : 'en';
}

const state = $state({ lang: initial() });
if (typeof document !== 'undefined') document.documentElement.lang = state.lang;

export const lang = () => state.lang;

export function setLang(l: Lang) {
  state.lang = l;
  document.documentElement.lang = l;
  try {
    localStorage.setItem(KEY, l);
  } catch {
    /* ignore */
  }
}

/** The step-by-step guide for connecting a local language model (public/assistant-setup.html). */
export const setupGuideUrl = () => `${import.meta.env.BASE_URL}assistant-setup.html#${state.lang}`;

/** Locale for dates and numbers. */
export const locale = () => (state.lang === 'de' ? 'de-CH' : 'en-GB');

export function t(text: string, vars?: Record<string, string | number>): string {
  const out = state.lang === 'de' ? (de[text] ?? text) : text;
  return vars ? out.replace(/\{(\w+)\}/g, (m, k) => (k in vars ? String(vars[k]) : m)) : out;
}

/** Singular or plural; {n} is replaced by the number. */
export const tn = (n: number, one: string, many: string, vars?: Record<string, string | number>) =>
  t(n === 1 ? one : many, { n, ...vars });

/** Date and time in the interface language. */
export const fmtDate = (ms: number, opts: Intl.DateTimeFormatOptions = { dateStyle: 'medium', timeStyle: 'short' }) =>
  new Date(ms).toLocaleString(locale(), opts);
