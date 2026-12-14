/// <reference lib="dom" />
// (DOM types: code in page.evaluate runs in the browser.)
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

test('a map can be renamed in the library, also when it is not open', async ({ page }) => {
  await signIn(page);
  await addFiles(page, ['e2e/fixtures/Own.tsv']);
  // the open map: with the ✎ button
  const own = page.locator('.maps li', { hasText: 'Own' });
  await own.hover();
  await own.getByRole('button', { name: 'Rename' }).click();
  await page.locator('.map-rename input').fill('Water cycle');
  await page.keyboard.press('Enter');
  await expect(page.locator('.title-input')).toHaveValue('Water cycle');
  // another map: with a right-click; Escape cancels
  const other = page.locator('.map-open', { hasText: 'Untitled map' });
  await other.click({ button: 'right' });
  await page.locator('.map-rename input').fill('Nope');
  await page.keyboard.press('Escape');
  await expect(page.locator('.map-open', { hasText: 'Untitled map' })).toBeVisible();
  await other.click({ button: 'right' });
  await page.locator('.map-rename input').fill('Photosynthesis');
  await page.keyboard.press('Enter');
  await expect(page.locator('.map-open', { hasText: 'Photosynthesis' })).toBeVisible();
  await expect(page.locator('.title-input')).toHaveValue('Water cycle');
  await reopen(page);
  await expect(page.locator('.map-open', { hasText: 'Photosynthesis' })).toBeVisible();
  await expect(page.locator('.map-open', { hasText: 'Water cycle' })).toBeVisible();
});

for (const [menu, file] of [['ConceptMappR map (JSON)', 'Own.cmap.json'], ['Edge list (Excel)', 'Own.xlsx'], ['Analysis (Excel)', 'Own-analysis.xlsx']] as const) {
  test(`an exported file can be imported again: ${menu}`, async ({ page }, info) => {
    await signIn(page);
    await addFiles(page, ['e2e/fixtures/Own.tsv']);
    await page.locator('.svelte-flow__pane').dblclick({ position: { x: 120, y: 650 } }); // an isolated concept
    await expect(page.locator('.inline-editor')).toBeFocused();
    await page.keyboard.type('Alone');
    await page.keyboard.press('Enter');
    await saved(page);
    await page.getByRole('button', { name: 'Export' }).click();
    const [download] = await Promise.all([page.waitForEvent('download'), page.getByRole('menuitem', { name: menu }).click()]);
    expect(download.suggestedFilename()).toBe(file);
    const path = info.outputPath(file);
    await download.saveAs(path);
    // delete the map, or the dialog would skip the file as “already in your maps”
    const own = page.locator('.maps li', { hasText: 'Own' });
    await own.hover();
    await own.getByTitle('Delete', { exact: true }).click();
    await own.getByRole('button', { name: 'Delete?' }).click();
    await expect(page.locator('.map-open')).toHaveCount(1);

    await page.locator('.lib-add > .btn').click();
    await page.getByRole('button', { name: /From files or links/ }).click();
    await page.locator('.dialog input[type=file]').setInputFiles(path);
    await expect(page.locator('.add-list li')).toHaveCount(1);
    await expect(page.locator('.add-list li')).toContainText('4 concepts');
    await page.locator('.dialog footer .btn.primary').click();
    await expect(page.locator('.dialog')).toHaveCount(0);
    await expect(page.locator('.map-open')).toHaveCount(2);
    await expect(page.locator('.svelte-flow__node-concept')).toHaveCount(4);
    for (const label of ['Sun', 'Water', 'Clouds', 'Alone']) await expect(concept(page, label)).toBeVisible();
    await expect(page.locator('.svelte-flow__edge')).toHaveCount(2);
    await expect(page.locator('.svelte-flow').getByText('heats', { exact: true })).toBeVisible();
  });
}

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

test('aggregated map: the slider keeps edits, and replay and restore ignore the threshold', async ({ page }) => {
  await signIn(page);
  const files = ['Elias', 'Emma', 'Jonas'].map((n) => `samples/aggregation/students/${n}.tsv`);
  await addFiles(page, files, 'Class 3a');
  await page.locator('.group-more').first().click();
  await page.getByRole('button', { name: 'Aggregate this group…' }).click();
  await page.locator('.dialog footer .btn.primary').click();
  await expect(page.locator('#agg-min')).toBeVisible({ timeout: 20_000 });
  const concepts = page.locator('.svelte-flow__node-concept');
  await page.locator('#agg-min').fill('2');
  await expect(concepts.first()).toBeVisible();
  const atTwo = await concepts.count();

  // Delete a concept by hand: it stays deleted when the slider moves.
  const gone = (await concepts.first().innerText()).split('\n')[0];
  await concepts.first().click();
  await page.keyboard.press('Delete');
  await expect(concepts).toHaveCount(atTwo - 1);
  await page.locator('#agg-min').fill('1');
  await expect.poll(() => concepts.count()).toBeGreaterThan(atTwo - 1);
  const atOne = await concepts.count();
  await expect(concept(page, gone)).toHaveCount(0);
  await page.locator('#agg-min').fill('2');
  await expect(concepts).toHaveCount(atTwo - 1);
  await saved(page);
  await page.getByRole('button', { name: 'Save version' }).click();

  // More concepts shown, then replay: nothing counts as new.
  await page.locator('#agg-min').fill('1');
  await expect(concepts).toHaveCount(atOne);
  await saved(page);
  await page.getByRole('button', { name: 'Replay all versions' }).click();
  const bar = page.locator('.replay-bar');
  await expect(bar).toContainText('+0 new');
  await expect(bar).toContainText('−0 removed');
  await expect(bar).toContainText('0 edited');
  // Moving the slider during the replay changes the map, not only what the replay shows.
  await page.waitForTimeout(4500); // the replay has ended
  await page.locator('#agg-min').fill('2');
  await expect(concepts).toHaveCount(atTwo - 1);
  await page.getByRole('button', { name: 'Done' }).click();
  await expect(bar).toHaveCount(0);
  await expect(concepts).toHaveCount(atTwo - 1);
  await page.locator('#agg-min').fill('1');
  await expect(concepts).toHaveCount(atOne);

  // While a replay is open, no version can be saved or deleted.
  await page.getByRole('button', { name: 'Replay all versions' }).click();
  await expect(page.getByRole('button', { name: 'Save version' })).toBeDisabled();
  await page.getByRole('button', { name: 'Done' }).click();
  await expect(page.getByRole('button', { name: 'Save version' })).toBeEnabled();

  // Restoring the version brings back its threshold too.
  await page.locator('.versions .version-head').first().click();
  await page.getByRole('button', { name: 'Restore here' }).click();
  await expect(concepts).toHaveCount(atTwo - 1);
  await expect(page.locator('#agg-min')).toHaveValue('2');
});

test('a version can be deleted', async ({ page }) => {
  await signIn(page);
  await addFiles(page, ['e2e/fixtures/Own.tsv']);
  await saved(page);
  const save = page.getByRole('button', { name: 'Save version' });
  await save.click();
  await page.waitForTimeout(50);
  await save.click();
  const versions = page.locator('.versions .version-head');
  await expect(versions).toHaveCount(2);
  await versions.first().click();
  await page.getByRole('button', { name: 'Delete', exact: true }).click();
  await page.getByRole('button', { name: 'Delete version?' }).click();
  await expect(versions).toHaveCount(1);
  await reopen(page);
  await expect(page.locator('.versions .version-head')).toHaveCount(1);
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

test('a site can set the language model so that users cannot change it', async ({ page }) => {
  // What the Docker image writes into config.js with LLM_LOCKED=true.
  await page.route('**/config.js', (r) =>
    r.fulfill({ contentType: 'text/javascript', body: 'window.CONCEPTMAPPR_CONFIG = { llm: { baseUrl: "/site-llm", model: "site-model", locked: true } };' }),
  );
  await page.route('**/site-llm/models', (r) => r.fulfill({ json: { data: [{ id: 'other-model' }, { id: 'site-model' }] } }));
  await signIn(page);
  await page.locator('.tabs button', { hasText: 'Assistant' }).click();
  await expect(page.locator('.model-fixed')).toHaveText('site-model');
  await expect(page.locator('.status-dot.ok')).toBeVisible();
  await expect(page.locator('.model-select')).toHaveCount(0);
  await expect(page.getByRole('button', { name: /Connection/ })).toHaveCount(0);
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

  test('several concepts can be selected by tapping or with a box, and deleted with the toolbar', async ({ page }) => {
    await signIn(page);
    await page.getByRole('button', { name: 'Show or hide the map library' }).click();
    await addFiles(page, ['samples/comparison/PrimaryMap1.txt']);
    await expect(page.locator('.title-input')).toHaveValue('PrimaryMap1'); // opens right away
    const nodes = page.locator('.svelte-flow__node-concept');
    const total = await nodes.count();
    const del = page.getByRole('button', { name: 'Delete selection (Del)' });
    await expect(del).toBeDisabled();

    // Select mode: taps add to the selection, a tap on empty space keeps it.
    await page.getByRole('button', { name: 'Select several' }).click();
    await nodes.getByText('Pi', { exact: true }).tap();
    await nodes.getByText('Rho', { exact: true }).tap();
    await nodes.getByText('Sigma', { exact: true }).tap();
    await nodes.getByText('Sigma', { exact: true }).tap(); // tapped again: out of the selection
    const pane = (await page.locator('.svelte-flow__pane').boundingBox())!;
    await page.touchscreen.tap(pane.x + 5, pane.y + 5);
    await expect(del).toHaveText('2');

    await del.tap();
    await expect(nodes).toHaveCount(total - 2);
    await expect(del).toBeDisabled();
    await page.getByTitle('Undo (⌘/Ctrl Z)').tap();
    await expect(nodes).toHaveCount(total);

    // Dragging on empty space draws a selection box instead of moving the map.
    await page.locator('.svelte-flow__controls-zoomout').click();
    await page.locator('.svelte-flow__controls-zoomout').click();
    const boxes = await Promise.all((await nodes.all()).map((n) => n.boundingBox()));
    const x0 = Math.min(...boxes.map((b) => b!.x)) - 10, y0 = Math.min(...boxes.map((b) => b!.y)) - 10;
    const x1 = Math.max(...boxes.map((b) => b!.x + b!.width)) + 10, y1 = Math.max(...boxes.map((b) => b!.y + b!.height)) + 10;
    await page.mouse.move(x0, y0);
    await page.mouse.down();
    await page.mouse.move(x1, y1, { steps: 8 });
    await page.mouse.up();
    await expect(page.locator('.svelte-flow__node-concept.selected')).toHaveCount(total);
    await page.getByRole('button', { name: 'Select several' }).click();
    await expect(page.getByRole('button', { name: 'Select several' })).toHaveAttribute('aria-pressed', 'false');
  });

  test('in select mode, two fingers still move and zoom the map', async ({ page }) => {
    await signIn(page);
    await page.getByRole('button', { name: 'Show or hide the map library' }).click();
    await addFiles(page, ['samples/comparison/PrimaryMap1.txt']);
    await expect(page.locator('.title-input')).toHaveValue('PrimaryMap1');
    await page.getByRole('button', { name: 'Select several' }).click();
    await page.locator('.svelte-flow__node-concept').getByText('Pi', { exact: true }).tap();
    const viewport = () => page.locator('.svelte-flow__viewport').getAttribute('style');
    const before = await viewport();

    // Two points on empty space, 60 px apart, moved apart to 180 px (a real two-finger touch).
    const [a, b] = await page.evaluate(() => {
      const r = document.querySelector('.svelte-flow__pane')!.getBoundingClientRect();
      const free = (x: number, y: number) => document.elementFromPoint(x, y)?.classList.contains('svelte-flow__pane');
      for (let y = r.bottom - 120; y > r.top + 120; y -= 20)
        for (let x = r.left + 100; x < r.right - 160; x += 20)
          if ([-90, -30, 30, 90].every((d) => free(x + 60 + d, y))) return [{ x: x + 30, y }, { x: x + 90, y }];
      throw new Error('no empty space');
    });
    // Records whether the selection ever disappears from the screen during the gesture (flicker).
    await page.evaluate(() => {
      const w = window as unknown as { minSelected: number };
      w.minSelected = 99;
      const check = () => (w.minSelected = Math.min(w.minSelected, document.querySelectorAll('.svelte-flow__node-concept.selected').length));
      const frame = () => { check(); requestAnimationFrame(frame); };
      requestAnimationFrame(frame);
    });
    const cdp = await page.context().newCDPSession(page);
    const touch = (type: 'touchStart' | 'touchMove' | 'touchEnd', d: number) =>
      cdp.send('Input.dispatchTouchEvent', {
        type,
        touchPoints: type === 'touchEnd' ? [] : [{ x: a.x - d, y: a.y, id: 1 }, { x: b.x + d, y: b.y, id: 2 }],
      });
    // As with a real hand: the first finger lands and moves a little before the second one.
    await cdp.send('Input.dispatchTouchEvent', { type: 'touchStart', touchPoints: [{ x: a.x, y: a.y, id: 1 }] });
    for (const d of [4, 8, 12]) await cdp.send('Input.dispatchTouchEvent', { type: 'touchMove', touchPoints: [{ x: a.x - d, y: a.y + d, id: 1 }] });
    await touch('touchStart', 0);
    for (const d of [10, 20, 30, 40, 50, 60]) await touch('touchMove', d);
    // Real fingers are lifted one after the other.
    await cdp.send('Input.dispatchTouchEvent', { type: 'touchMove', touchPoints: [{ x: a.x - 60, y: a.y, id: 1 }] });
    await page.waitForTimeout(150);
    await touch('touchEnd', 60);

    await page.waitForTimeout(150);
    expect(await page.evaluate(() => (window as unknown as { minSelected: number }).minSelected)).toBe(1);
    const after = await viewport();
    const scale = (s: string | null) => Number(/scale\(([\d.]+)\)/.exec(s ?? '')![1]);
    expect(scale(after)).toBeGreaterThan(scale(before) * 2);
    await expect(page.locator('.svelte-flow__node-concept.selected')).toHaveCount(1);
    await expect(page.locator('.svelte-flow__selection')).toHaveCount(0);

    // The first finger on a concept: the concept is not dragged and the selection stays.
    const rho = page.locator('.svelte-flow__node-concept').filter({ has: page.getByText('Rho', { exact: true }) });
    const rhoBox = (await rho.boundingBox())!;
    const rhoAt = await rho.getAttribute('style');
    const p1 = { x: rhoBox.x + rhoBox.width / 2, y: rhoBox.y + rhoBox.height / 2 };
    await cdp.send('Input.dispatchTouchEvent', { type: 'touchStart', touchPoints: [{ x: p1.x, y: p1.y, id: 1 }] });
    for (const d of [4, 8, 12]) await cdp.send('Input.dispatchTouchEvent', { type: 'touchMove', touchPoints: [{ x: p1.x + d, y: p1.y, id: 1 }] });
    const p2 = { x: p1.x + 12, y: p1.y + 150 };
    await cdp.send('Input.dispatchTouchEvent', { type: 'touchStart', touchPoints: [{ x: p1.x + 12, y: p1.y, id: 1 }, { ...p2, id: 2 }] });
    for (const d of [10, 20, 30]) await cdp.send('Input.dispatchTouchEvent', { type: 'touchMove', touchPoints: [{ x: p1.x + 12, y: p1.y - d, id: 1 }, { x: p2.x, y: p2.y + d, id: 2 }] });
    await cdp.send('Input.dispatchTouchEvent', { type: 'touchEnd', touchPoints: [] });
    await expect(page.locator('.svelte-flow__node-concept.selected')).toHaveText(['Pi']);
    expect(await rho.getAttribute('style')).toMatch(/translate\([^)]*\)/);
    expect(/translate\(([^)]*)\)/.exec((await rho.getAttribute('style'))!)![1]).toBe(/translate\(([^)]*)\)/.exec(rhoAt!)![1]);
  });
});
