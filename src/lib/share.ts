// Sending a map without a server: the map is compressed into the link itself
// (after "#map="). The part after "#" is never sent to the web server, so the
// map only travels through the channel people choose (e-mail, chat, LMS).

import type { ConceptMap } from './model';

export type Shared = { v: 1; from: string; map: ConceptMap };

const PREFIX = 'map=';

async function pipe(bytes: Uint8Array, stream: CompressionStream | DecompressionStream): Promise<Uint8Array> {
  const out = new Blob([bytes as Uint8Array<ArrayBuffer>]).stream().pipeThrough(stream);
  return new Uint8Array(await new Response(out).arrayBuffer());
}

const toBase64Url = (bytes: Uint8Array) => {
  let s = '';
  for (let i = 0; i < bytes.length; i += 0x8000) s += String.fromCharCode(...bytes.subarray(i, i + 0x8000));
  return btoa(s).replace(/\+/g, '-').replace(/\//g, '_').replace(/=+$/, '');
};

const fromBase64Url = (code: string) => {
  const b = atob(code.replace(/-/g, '+').replace(/_/g, '/'));
  return Uint8Array.from(b, (c) => c.charCodeAt(0));
};

/** The code for a map: compressed JSON, URL-safe. */
export async function encodeMap(map: ConceptMap, from: string): Promise<string> {
  const json = JSON.stringify({ v: 1, from, map } satisfies Shared);
  return toBase64Url(await pipe(new TextEncoder().encode(json), new CompressionStream('deflate-raw')));
}

/** A link that opens the app and offers to add the map. */
export const shareLink = (code: string) => `${location.origin}${import.meta.env.BASE_URL}#${PREFIX}${code}`;

/** Reads a shared map from a link or a bare code; throws if it is not one. */
export async function decodeShared(linkOrCode: string): Promise<Shared> {
  const text = linkOrCode.trim();
  const i = text.indexOf(`#${PREFIX}`);
  const code = (i >= 0 ? text.slice(i + PREFIX.length + 1) : text).replace(/\s+/g, '');
  const bytes = await pipe(fromBase64Url(code), new DecompressionStream('deflate-raw'));
  const data = JSON.parse(new TextDecoder().decode(bytes)) as Shared;
  if (data?.v !== 1 || data.map?.format !== 'conceptmappr' || !Array.isArray(data.map.nodes)) throw new Error('invalid');
  return data;
}

/** The code in the page address, if the app was opened with a shared map. */
export function sharedCodeInUrl(): string | null {
  const h = location.hash.slice(1);
  return h.startsWith(PREFIX) ? h.slice(PREFIX.length) : null;
}

/**
 * All shared-map codes in a text (e.g. a pasted e-mail thread, chat or forum
 * page with many links). A code ends at the first character that cannot be
 * part of it; duplicates are dropped.
 */
export function findSharedCodes(text: string): string[] {
  const codes = [...text.matchAll(new RegExp(`#${PREFIX}([A-Za-z0-9_-]+)`, 'g'))].map((m) => m[1]);
  return [...new Set(codes)];
}
