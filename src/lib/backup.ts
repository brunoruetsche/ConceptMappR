// When to remind people to back up their profile. Maps live only in this
// browser: clearing browsing data, a reset school computer or (in Safari) weeks
// without a visit can delete them. A backup file is the only safe copy.

export const DAY = 86_400_000;

/** Days between reminders; shorter when the browser does not promise to keep the data. */
export const backupInterval = (persisted: boolean | null) => (persisted ? 7 : 3) * DAY;

/**
 * Remind when maps changed since the last backup, the last backup (or the
 * profile, if never backed up) is older than the interval, and the reminder
 * was not postponed.
 */
export function backupDue(
  user: { createdAt: number; lastBackup?: number },
  maps: { updatedAt: number }[],
  persisted: boolean | null,
  now = Date.now(),
  snoozedUntil = 0,
): boolean {
  if (now < snoozedUntil) return false;
  const since = user.lastBackup ?? 0;
  if (!maps.some((m) => m.updatedAt > since)) return false;
  return now - (user.lastBackup ?? user.createdAt) > backupInterval(persisted);
}

/** “Later” postpones the reminder by a few days (per profile, in this browser). */
const snoozeKey = (userId: string) => `conceptmappr:backup-later:${userId}`;
export function snoozedUntil(userId: string): number {
  try {
    return Number(localStorage.getItem(snoozeKey(userId))) || 0;
  } catch {
    return 0;
  }
}
export function snooze(userId: string, days = 3, now = Date.now()): number {
  const until = now + days * DAY;
  try {
    localStorage.setItem(snoozeKey(userId), String(until));
  } catch {
    /* ignore */
  }
  return until;
}
