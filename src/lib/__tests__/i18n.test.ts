import { readFileSync, readdirSync, statSync } from 'node:fs';
import { join } from 'node:path';
import { describe, expect, it } from 'vitest';
import { de } from '../i18n/de';
import { CANVAS_STYLES, THEMES } from '../model';

/** All source files of the app. */
function files(dir: string): string[] {
  return readdirSync(dir).flatMap((f) => {
    const p = join(dir, f);
    if (statSync(p).isDirectory()) return f === '__tests__' || f === 'i18n' ? [] : files(p);
    return /\.(svelte|ts)$/.test(f) ? [p] : [];
  });
}

const str = String.raw`'((?:\\.|[^'\\])*)'|"((?:\\.|[^"\\])*)"`;
const T = new RegExp(String.raw`(?<![\w.$])t\(\s*(?:${str})`, 'g');
const TN = new RegExp(String.raw`(?<![\w.$])tn\([^,]+,\s*(?:${str})\s*,\s*(?:${str})`, 'g');

/** Texts translated at runtime from data (t(name) etc.). */
const DYNAMIC = [
  ...Object.values(CANVAS_STYLES).flatMap((s) => [s.label, s.hint]),
  ...THEMES.map((t) => t.name),
  'Ocean', 'Plum', 'Coral', 'Citrus', 'Mint', // palettes (App.svelte)
  'Degree', 'Betweenness', 'Closeness', // MEASURE_NAMES
  'Rounded', 'Rectangle', 'Ellipse', 'Diamond', 'Hexagon', // SHAPE_NAMES
  'add concept', 'add link', 'relabel', 'check', // suggestion types
];

export function usedTexts(): string[] {
  const found = new Set<string>(DYNAMIC);
  for (const f of files(join(__dirname, '..', '..'))) {
    const src = readFileSync(f, 'utf8');
    for (const m of src.matchAll(T)) found.add(m[1] ?? m[2]);
    for (const m of src.matchAll(TN)) {
      found.add(m[1] ?? m[2]);
      found.add(m[3] ?? m[4]);
    }
  }
  return [...found].map((s) => s.replace(/\\'/g, "'").replace(/\\"/g, '"'));
}

describe('German translation', () => {
  it('covers every text of the interface', () => {
    const missing = usedTexts().filter((s) => !(s in de));
    expect(missing).toEqual([]);
  });

  it('has no leftover translations', () => {
    const used = new Set(usedTexts());
    expect(Object.keys(de).filter((k) => !used.has(k))).toEqual([]);
  });

  it('keeps placeholders and markup', () => {
    for (const [en, tr] of Object.entries(de)) {
      const marks = (s: string) => [...s.matchAll(/\{\w+\}|<\/?\w+[^>]*>/g)].map((m) => m[0]).sort();
      expect(marks(tr), en).toEqual(marks(en));
    }
  });
});
