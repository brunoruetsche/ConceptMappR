import { createStore, del, get, set, setMany, type UseStore } from 'idb-keyval';
import { uid, type ConceptMap } from './model';
import { t } from './i18n.svelte';

// Local-only persistence in the browser (IndexedDB). Every profile gets its
// own database. Nothing is sent to a server: profiles can be moved between
// browsers and kept safe with a backup file (exportProfile / importProfile).

export type User = { id: string; name: string; color: string; createdAt: number; db: string; lastBackup?: number };

const usersStore = createStore('conceptmappr-users', 'users');
const LEGACY_DB = 'conceptmappr'; // maps created before users existed
// The open profile's database. Opened only on sign-in: an open connection
// keeps the browser from deleting that database.
let store: UseStore | null = null;
let storeDb = '';
const cur = () => {
  if (!store) throw new Error(t('No profile is open.'));
  return store;
};

/** Close a store's connection (needed before its database can be deleted). */
const closeStore = (s: UseStore) => s('readonly', (os) => os.transaction.db.close()).catch(() => undefined);

function deleteDb(name: string) {
  return new Promise<void>((resolve) => {
    const req = indexedDB.deleteDatabase(name);
    req.onsuccess = req.onerror = () => resolve();
    req.onblocked = () => resolve(); // finishes once the last connection closes
  });
}

const COLORS = ['#4f46e5', '#0891b2', '#059669', '#d97706', '#e11d48', '#7c3aed', '#2563eb', '#db2777'];

export async function listUsers(): Promise<User[]> {
  const stored = await get<User[]>('users', usersStore);
  if (stored) return stored; // once the list exists, never adopt again (or deleted profiles come back)
  // Adopt maps from before user profiles existed.
  const ls = createStore(LEGACY_DB, 'maps');
  const legacy = await get<MapSummary[]>('index', ls);
  await closeStore(ls);
  if (!legacy?.length) return [];
  const users = [{ id: uid('u'), name: t('Me'), color: COLORS[0], createdAt: Date.now(), db: LEGACY_DB }];
  await set('users', users, usersStore);
  return users;
}

export async function addUser(name: string): Promise<User> {
  const users = await listUsers();
  const id = uid('u');
  const user = { id, name: name.trim(), color: COLORS[users.length % COLORS.length], createdAt: Date.now(), db: `conceptmappr-${id}` };
  await set('users', [...users, user], usersStore);
  return user;
}

export async function deleteUser(user: User) {
  const users = (await listUsers()).filter((u) => u.id !== user.id);
  await set('users', users, usersStore);
  if (store && storeDb === user.db) {
    await closeStore(store);
    store = null;
    storeDb = '';
  }
  await deleteDb(user.db);
}

async function updateUser(id: string, patch: Partial<User>) {
  const users = (await listUsers()).map((u) => (u.id === id ? { ...u, ...patch } : u));
  await set('users', users, usersStore);
  return users.find((u) => u.id === id);
}

export async function useUser(user: User) {
  if (store && storeDb !== user.db) await closeStore(store);
  if (storeDb !== user.db || !store) store = createStore(user.db, 'maps');
  storeDb = user.db;
}

/** Sample maps are added once, to a new profile, not again after deleting all maps. */
export const isSeeded = async () => !!(await get<boolean>('seeded', cur()));
export const markSeeded = () => set('seeded', true, cur());

/** Group names of the open profile (groups can exist without maps). */
export const listGroups = async () => (await get<string[]>('groups', cur())) ?? [];
export const saveGroups = (groups: string[]) => set('groups', groups, cur());

export type MapSummary = { id: string; title: string; updatedAt: number; receivedFrom?: string; aggregate?: number; group?: string };
/** What the map list shows of a map. */
const summary = (m: ConceptMap): MapSummary => ({
  id: m.id,
  title: m.title,
  updatedAt: m.updatedAt,
  ...(m.receivedFrom ? { receivedFrom: m.receivedFrom } : {}),
  ...(m.aggregate ? { aggregate: m.aggregate.maps.length } : {}),
  ...(m.group ? { group: m.group } : {}),
});
export type Version = { at: number; name: string; map: ConceptMap };

export async function listMaps(): Promise<MapSummary[]> {
  return ((await get<MapSummary[]>('index', cur())) ?? []).sort((a, b) => b.updatedAt - a.updatedAt);
}

export const loadMap = (id: string) => get<ConceptMap>(`map:${id}`, cur());

export async function saveMap(map: ConceptMap) {
  const store = cur();
  await set(`map:${map.id}`, map, store);
  const index = (await get<MapSummary[]>('index', store)) ?? [];
  const entry = summary(map);
  const i = index.findIndex((m) => m.id === map.id);
  if (i >= 0) index[i] = entry;
  else index.push(entry);
  await set('index', index, store);
}

export async function deleteMap(id: string) {
  const store = cur();
  await del(`map:${id}`, store);
  await del(`versions:${id}`, store);
  const index = ((await get<MapSummary[]>('index', store)) ?? []).filter((m) => m.id !== id);
  await set('index', index, store);
}

export const listVersions = async (id: string) => (await get<Version[]>(`versions:${id}`, cur())) ?? [];

export async function deleteVersion(mapId: string, at: number) {
  const versions = (await listVersions(mapId)).filter((v) => v.at !== at);
  await set(`versions:${mapId}`, versions, cur());
}

export async function saveVersion(map: ConceptMap, name: string) {
  const versions = await listVersions(map.id);
  versions.unshift({ at: Date.now(), name, map });
  await set(`versions:${map.id}`, versions.slice(0, 50), cur());
}

const SETTINGS_KEY = 'conceptmappr:settings';
export function loadSettings<T>(fallback: T): T {
  try {
    return { ...fallback, ...JSON.parse(localStorage.getItem(SETTINGS_KEY) ?? '{}') };
  } catch {
    return fallback;
  }
}
export function saveSettings(s: unknown) {
  try {
    localStorage.setItem(SETTINGS_KEY, JSON.stringify(s));
  } catch {
    /* ignore */
  }
}

// --- Profile backups --------------------------------------------------------------

export type ProfileBackup = {
  format: 'conceptmappr-profile';
  version: 1;
  exportedAt: number;
  profile: { name: string; color: string; createdAt: number };
  maps: ConceptMap[];
  versions: Record<string, Version[]>;
};

/** Everything of one profile (maps and their saved versions) as one object. */
export async function exportProfile(user: User): Promise<ProfileBackup> {
  const s = createStore(user.db, 'maps');
  const maps: ConceptMap[] = [];
  const versions: Record<string, Version[]> = {};
  try {
    const index = (await get<MapSummary[]>('index', s)) ?? [];
    for (const { id } of index) {
      const m = await get<ConceptMap>(`map:${id}`, s);
      if (!m) continue;
      maps.push(m);
      const v = await get<Version[]>(`versions:${id}`, s);
      if (v?.length) versions[id] = v;
    }
  } finally {
    await closeStore(s);
  }
  return {
    format: 'conceptmappr-profile',
    version: 1,
    exportedAt: Date.now(),
    profile: { name: user.name, color: user.color, createdAt: user.createdAt },
    maps,
    versions,
  };
}

/** Remember when a profile was last backed up (to remind people). */
export const markBackedUp = (user: User) => updateUser(user.id, { lastBackup: Date.now() });

const isMap = (m: unknown): m is ConceptMap =>
  !!m && typeof m === 'object' && (m as ConceptMap).format === 'conceptmappr' && typeof (m as ConceptMap).id === 'string' && Array.isArray((m as ConceptMap).nodes) && Array.isArray((m as ConceptMap).edges);

/** Restore a backup as a new profile; existing profiles are never overwritten. */
export async function importProfile(text: string): Promise<User> {
  let b: ProfileBackup;
  try {
    b = JSON.parse(text);
  } catch {
    throw new Error(t('This is not a ConceptMappR profile backup.'));
  }
  if (b?.format !== 'conceptmappr-profile' || !Array.isArray(b.maps)) {
    if ((b as unknown as ConceptMap)?.format === 'conceptmappr') throw new Error(t('This is a single exported map, not a profile backup. Open a profile and use Import… in the map library to add it.'));
    throw new Error(t('This is not a ConceptMappR profile backup.'));
  }
  const maps = b.maps.filter(isMap);
  const users = await listUsers();
  const base = String(b.profile?.name || t('Restored profile')).trim().slice(0, 40);
  let name = base;
  for (let i = 2; users.some((u) => u.name === name); i++) name = `${base} (${i})`;

  const id = uid('u');
  const user: User = {
    id,
    name,
    color: b.profile?.color || COLORS[users.length % COLORS.length],
    createdAt: b.profile?.createdAt || Date.now(),
    db: `conceptmappr-${id}`,
    lastBackup: b.exportedAt,
  };
  const s = createStore(user.db, 'maps');
  const entries: [string, unknown][] = [['seeded', true], ['index', maps.map(summary)]];
  for (const m of maps) {
    entries.push([`map:${m.id}`, m]);
    const v = b.versions?.[m.id];
    if (Array.isArray(v) && v.length) entries.push([`versions:${m.id}`, v.filter((x) => isMap(x?.map))]);
  }
  try {
    await setMany(entries, s);
    await set('users', [...users, user], usersStore);
  } catch (e) {
    await closeStore(s);
    await deleteDb(user.db);
    throw e;
  }
  await closeStore(s);
  return user;
}

/** Ask the browser not to clear this site's data automatically (e.g. when disk space runs low). */
/**
 * Asks the browser to keep this site's data (not to delete it when space runs
 * low or the site goes unused). Returns whether it does; null if unknown.
 */
export async function requestPersistence(): Promise<boolean | null> {
  try {
    if (!navigator.storage?.persist) return null;
    return (await navigator.storage.persisted()) || (await navigator.storage.persist());
  } catch {
    return null;
  }
}

/** A message people can act on when the browser refuses to store something. */
export function storageError(e: unknown): string {
  const name = (e as Error)?.name ?? '';
  if (name === 'QuotaExceededError' || /quota/i.test(String((e as Error)?.message)))
    return t('The browser storage for this site is full. Remove large images or maps you no longer need, and download a backup of your profile.');
  if (name === 'InvalidStateError' || name === 'SecurityError')
    return t('This browser does not allow this site to store data (for example in some private windows).');
  return t('The browser refused to store the data ({msg}).', { msg: (e as Error)?.message || name || '?' });
}
