import { describe, expect, it } from 'vitest';
import { backupDue, DAY } from '../backup';

describe('backup reminder', () => {
  const now = 100 * DAY;
  const user = { createdAt: now - 30 * DAY };

  it('reminds when maps changed and there was never a backup', () => {
    expect(backupDue(user, [{ updatedAt: now - DAY }], true, now)).toBe(true);
  });

  it('stays quiet when nothing changed since the last backup', () => {
    expect(backupDue({ ...user, lastBackup: now - 20 * DAY }, [{ updatedAt: now - 25 * DAY }], true, now)).toBe(false);
  });

  it('stays quiet for a new profile and right after a backup', () => {
    expect(backupDue({ createdAt: now - DAY }, [{ updatedAt: now }], true, now)).toBe(false);
    expect(backupDue({ ...user, lastBackup: now - 2 * DAY }, [{ updatedAt: now }], true, now)).toBe(false);
  });

  it('reminds sooner when the browser does not promise to keep the data', () => {
    const u = { ...user, lastBackup: now - 4 * DAY };
    expect(backupDue(u, [{ updatedAt: now }], true, now)).toBe(false);
    expect(backupDue(u, [{ updatedAt: now }], false, now)).toBe(true);
  });

  it('can be postponed', () => {
    expect(backupDue(user, [{ updatedAt: now }], true, now, now + DAY)).toBe(false);
    expect(backupDue(user, [{ updatedAt: now }], true, now + 2 * DAY, now + DAY)).toBe(true);
  });
});
