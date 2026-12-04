import { expect, type Page } from '@playwright/test';
import { fileURLToPath } from 'node:url';

const root = fileURLToPath(new URL('..', import.meta.url));
/** A file of the repository, e.g. 'samples/comparison/PrimaryMap1.txt'. */
export const repoFile = (path: string) => root + path;

/** Opens the app and creates a profile (a fresh browser has none). */
export async function signIn(page: Page, name = 'Test') {
  await page.goto('/');
  await page.locator('.add-user input').fill(name);
  await page.locator('.add-user button[type=submit]').click();
  await expect(page.locator('.title-input')).toBeVisible();
}

/** Reloads the page and opens the profile again (the app always asks which profile). */
export async function reopen(page: Page, name = 'Test') {
  await page.reload();
  await page.locator('.profile', { hasText: name }).click();
  await expect(page.locator('.title-input')).toBeVisible();
}

/** Adds map files through “+ New map → From files or links…”, optionally into a group. */
export async function addFiles(page: Page, files: string[], group?: string) {
  await page.locator('.lib-add > .btn').click();
  await page.getByRole('button', { name: /From files or links/ }).click();
  await page.locator('.dialog input[type=file]').setInputFiles(files.map(repoFile));
  await expect(page.locator('.add-list li')).toHaveCount(files.length);
  if (group) await page.locator('#add-group').fill(group);
  await page.locator('.dialog footer .btn.primary').click();
  const withoutGroup = page.getByRole('button', { name: 'Add without group' });
  if (!group && files.length > 1) await withoutGroup.click();
  await expect(page.locator('.dialog')).toHaveCount(0);
}

/** Opens a map of the library by its title. */
export async function openMap(page: Page, title: string) {
  await page.locator('.map-open', { hasText: title }).first().click();
  await expect(page.locator('.title-input')).toHaveValue(title);
}

/** Opens the Compare tab with this reference map. */
export async function compareWith(page: Page, title: string) {
  await page.locator('.tabs button', { hasText: 'Compare' }).click();
  await page.locator('.panel-body select').first().selectOption({ label: title });
  await expect(page.locator('.score').first()).toBeVisible();
}

/** The four scores of the Compare tab, in %. */
export async function scores(page: Page) {
  const texts = await page.locator('.score-head b').allInnerTexts();
  return texts.map((t) => Number(t.replace('%', '')));
}

/** The section of the side panel with this title. */
export const section = (page: Page, title: string | RegExp) => page.locator('.section', { has: page.locator('.section-title', { hasText: title }) });

export const concept = (page: Page, label: string) => page.locator('.svelte-flow__node-concept', { hasText: label });
export const ghost = (page: Page, label: string) => page.locator('.svelte-flow__node-ghost', { hasText: label });
export const ghosts = (page: Page) => page.locator('.svelte-flow__node-ghost');

/** Waits until the open map is stored (autosave starts 600 ms after the last change). */
export async function saved(page: Page) {
  await page.waitForTimeout(900);
  await expect(page.locator('.save-state.saved')).toBeVisible({ timeout: 5000 });
}
