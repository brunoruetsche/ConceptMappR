// The main flows in a real browser, against the production build.
// Each test starts with an empty browser profile (no maps, no profiles).
import { expect, test } from '@playwright/test';
import { readFileSync } from 'node:fs';
import { addFiles, compareWith, concept, ghost, ghosts, openMap, reopen, repoFile, saved, scores, section, signIn } from './helpers.ts';

test('maps are kept in the browser', async ({ page }) => {
  await signIn(page);
  await page.locator('.title-input').fill('Water cycle');
  await page.locator('.svelte-flow__pane').dblclick({ position: { x: 400, y: 300 } });
  await expect(page.locator('.inline-editor')).toBeFocused();
  await page.keyboard.type('Sun');
  await page.keyboard.press('Enter');
  await expect(concept(page, 'Sun')).toBeVisible();
  await saved(page);

  await reopen(page);
  await expect(page.locator('.title-input')).toHaveValue('Water cycle');
  await expect(concept(page, 'Sun')).toBeVisible();
});

test('typo matching finds misspelt concepts and linking phrases', async ({ page }) => {
  // Expected values: samples/comparison/README.md
  await signIn(page);
  await addFiles(page, ['samples/comparison/PrimaryMap1.txt', 'samples/comparison/ComparisonMap1.txt']);
  await openMap(page, 'PrimaryMap1');
  await compareWith(page, 'ComparisonMap1');
  expect(await scores(page)).toEqual([100, 80, 90, 82]);

  await page.locator('.segmented button', { hasText: 'Allow typos' }).click();
  await expect.poll(() => scores(page)).toEqual([100, 90, 100, 91]);
  await expect(concept(page, 'Allpha').locator('.badge')).toHaveText('');  // drawn mark, no text
  await expect(concept(page, 'Allpha').locator('.badge svg')).toBeVisible();

  await page.getByLabel('Linking phrases must match').check();
  const similar = section(page, 'Similar');
  await expect(similar).toContainText('cases');
  await expect(similar).toContainText('explans');
});

test('dismissed suggestions stay away until they are brought back', async ({ page }) => {
  await signIn(page);
  await addFiles(page, ['e2e/fixtures/Own.tsv', 'e2e/fixtures/Reference.tsv']);
  await openMap(page, 'Own');
  await compareWith(page, 'Reference');
  const missing = section(page, 'Missing from my map');

  await missing.getByRole('button', { name: 'Show on map' }).click();
  await expect(ghosts(page)).toHaveCount(2); // Rain, Sea
  await ghost(page, 'Rain').getByRole('button').nth(1).click(); // ✕
  await expect(ghosts(page)).toHaveCount(1);
  // Rain and the two links that need it are faded in the list.
  await expect(missing.locator('li.dismissed')).toHaveCount(3);
  const rainRow = missing.locator('ul.cmp-list').first().locator('li', { hasText: 'Rain' });
  await rainRow.locator('.cmp-item').click({ force: true });
  await expect(ghosts(page)).toHaveCount(1);

  await rainRow.getByRole('button', { name: 'Bring back' }).click();
  await expect(ghost(page, 'Rain')).toBeVisible();
  await expect(missing.locator('li.dismissed')).toHaveCount(0);

  await missing.getByRole('button', { name: 'Hide' }).click();
  await expect(ghosts(page)).toHaveCount(0);
});

test('a deleted suggestion stays dismissed; an undone one comes back', async ({ page }) => {
  await signIn(page);
  await addFiles(page, ['e2e/fixtures/Own.tsv', 'e2e/fixtures/Reference.tsv']);
  await openMap(page, 'Own');
  await compareWith(page, 'Reference');
  const missing = section(page, 'Missing from my map');
  await missing.getByRole('button', { name: 'Show on map' }).click();

  await ghost(page, 'Rain').getByRole('button').first().click(); // ✓ accept
  await expect(concept(page, 'Rain')).toBeVisible();
  await concept(page, 'Rain').click();
  await page.keyboard.press('Delete');
  await expect(concept(page, 'Rain')).toHaveCount(0);
  await expect(ghost(page, 'Rain')).toHaveCount(0);
  const rainRow = missing.locator('ul.cmp-list').first().locator('li', { hasText: 'Rain' });
  await expect(rainRow).toHaveClass(/dismissed/);

  await rainRow.getByRole('button', { name: 'Bring back' }).click();
  await ghost(page, 'Rain').getByRole('button').first().click();
  await expect(concept(page, 'Rain')).toBeVisible();
  await page.locator('.svelte-flow__pane').click({ position: { x: 20, y: 20 } });
  await page.keyboard.press('ControlOrMeta+z');
  await expect(concept(page, 'Rain')).toHaveCount(0);
  await expect(ghost(page, 'Rain')).toBeVisible();
});

test('duplicate concepts can be merged', async ({ page }) => {
  await signIn(page);
  await addFiles(page, ['samples/comparison/Duplicates.txt']);
  await expect(page.locator('.svelte-flow__node-concept')).toHaveCount(5);
  await expect(page.getByText('Appears more than once:')).toBeVisible();
  await page.getByRole('button', { name: 'Merge all' }).click();
  await expect(page.locator('.svelte-flow__node-concept')).toHaveCount(4);
  await expect(page.getByText('Appears more than once:')).toHaveCount(0);
});

test('a group of maps can be aggregated, with a count on every concept and link', async ({ page }) => {
  await signIn(page);
  const files = ['Elias', 'Emma', 'Jonas'].map((n) => `samples/aggregation/students/${n}.tsv`);
  await addFiles(page, files, 'Class 3a');
  await page.locator('.group-more').first().click();
  await page.getByRole('button', { name: 'Aggregate this group…' }).click();
  await page.locator('.dialog footer .btn.primary').click();
  await expect(page.locator('#agg-min')).toBeVisible({ timeout: 20_000 });
  await page.locator('#agg-min').fill('1');

  const concepts = page.locator('.svelte-flow__node-concept');
  const labels = page.locator('.link-label');
  await expect(concepts.first()).toBeVisible();
  expect(await concepts.locator('.badge').count()).toBe(await concepts.count());
  expect(await labels.locator('.link-count').count()).toBe(await labels.count());
  await expect(concepts.locator('.badge').first()).toHaveText(/^\d\/3$/);

  // A higher threshold shows fewer links.
  const all = await labels.count();
  await page.locator('#agg-min').fill('3');
  await expect.poll(() => labels.count()).toBeLessThan(all);
});

test('a map sent as a link arrives with the sender’s name', async ({ page, browser }) => {
  await signIn(page, 'Lea');
  await addFiles(page, ['e2e/fixtures/Own.tsv']);
  await page.getByRole('button', { name: /^Export/ }).click();
  await page.getByRole('menuitem', { name: /Send map/ }).click();
  const link = page.locator('#send-link');
  await expect(link).toHaveValue(/#map=/);
  const url = new URL(await link.inputValue());

  // The teacher, in another browser.
  const teacher = await (await browser.newContext()).newPage();
  await signIn(teacher, 'Teacher');
  await teacher.goto(`/${url.hash}`);
  await expect(teacher.locator('.add-list li')).toContainText('from Lea');
  await teacher.locator('.dialog footer .btn.primary').click();
  await expect(teacher.locator('.map-open', { hasText: 'Own' })).toContainText('from Lea');
  await expect(concept(teacher, 'Clouds')).toBeVisible();
});

test('a profile backup can be restored in another browser', async ({ page, browser }, info) => {
  await signIn(page, 'Mia');
  await addFiles(page, ['e2e/fixtures/Own.tsv']);
  await saved(page);
  await page.locator('.user-chip').click();
  const [download] = await Promise.all([page.waitForEvent('download'), page.getByRole('button', { name: /Back up profile/ }).click()]);
  const file = info.outputPath('backup.json');
  await download.saveAs(file);
  const backup = JSON.parse(readFileSync(file, 'utf8'));
  expect(backup.maps.map((m: { title: string }) => m.title).sort()).toEqual(['Own', 'Untitled map']); // a new profile starts with an empty map

  const other = await (await browser.newContext()).newPage();
  await other.goto('/');
  const [chooser] = await Promise.all([other.waitForEvent('filechooser'), other.getByRole('button', { name: /Restore a profile/ }).click()]);
  await chooser.setFiles(file);
  await other.locator('.profile', { hasText: 'Mia' }).click();
  await openMap(other, 'Own');
  await expect(concept(other, 'Clouds')).toBeVisible();
});

test('the interface can be switched to German', async ({ page }) => {
  await page.goto('/');
  await page.locator('.lang-switch button', { hasText: 'Deutsch' }).click();
  await expect(page.locator('.add-user button[type=submit]')).toHaveText('Weiter');
  await page.locator('.add-user input').fill('Test');
  await page.locator('.add-user button[type=submit]').click();
  await expect(page.locator('.tabs')).toContainText('Vergleich');
  await reopen(page);
  await expect(page.locator('.tabs')).toContainText('Vergleich');
});

test('a backup reminder appears after some days, and “Later” postpones it', async ({ page }) => {
  await signIn(page);
  await addFiles(page, ['e2e/fixtures/Own.tsv']);
  await saved(page);
  const banner = page.locator('.backup-banner');
  await expect(banner).toHaveCount(0);

  // Eight days later.
  await page.clock.setFixedTime(Date.now() + 8 * 86_400_000);
  await reopen(page);
  await expect(banner).toBeVisible();
  await banner.getByRole('button', { name: 'Later' }).click();
  await expect(banner).toHaveCount(0);
  await reopen(page);
  await expect(banner).toHaveCount(0);
});

test('a backup ends the reminder', async ({ page }) => {
  await signIn(page);
  await addFiles(page, ['e2e/fixtures/Own.tsv']);
  await saved(page);
  await page.clock.setFixedTime(Date.now() + 8 * 86_400_000);
  await reopen(page);
  const banner = page.locator('.backup-banner');
  await Promise.all([page.waitForEvent('download'), banner.getByRole('button', { name: 'Back up now' }).click()]);
  await expect(banner).toHaveCount(0);
});

// The sample files used above must exist (they are part of the repository).
test.beforeAll(() => {
  for (const f of ['samples/comparison/PrimaryMap1.txt', 'samples/aggregation/students/Elias.tsv']) readFileSync(repoFile(f));
});

test.describe('on a phone', () => {
  test.use({ viewport: { width: 390, height: 844 }, hasTouch: true });

  test('the map gets the whole screen; library and side panel open on top of it, one at a time', async ({ page }) => {
    await signIn(page);
    await expect(page.locator('.library')).toHaveCount(0);
    await expect(page.locator('.sidepanel')).toBeHidden();
    expect((await page.locator('.canvas').boundingBox())!.width).toBe(390);

    await page.locator('.panel-toggle').click();
    await expect(page.locator('.sidepanel')).toBeVisible();
    await page.locator('.tabs button', { hasText: 'Analyze' }).click();
    await expect(page.locator('.panel-body')).toBeVisible();

    await page.getByRole('button', { name: 'Show or hide the map library' }).click();
    await expect(page.locator('.library')).toBeVisible();
    await expect(page.locator('.sidepanel')).toBeHidden();

    // Opening a map gets the library out of the way.
    await page.locator('.map-open').first().click();
    await expect(page.locator('.library')).toHaveCount(0);

    await page.locator('.panel-toggle').click();
    await page.locator('.panel-close').click();
    await expect(page.locator('.sidepanel')).toBeHidden();
  });
});
