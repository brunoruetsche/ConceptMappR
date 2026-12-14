<!--
  Add maps from links and files, many at once: paste any text containing links
  (e-mails, a chat, a forum thread), choose or drop files. Everything found is
  listed with checkboxes and added to one group.
-->
<script lang="ts">
  import { onMount } from 'svelte';
  import { app } from './state.svelte';
  import { decodeShared, findSharedCodes } from './share';
  import { importFile } from './io';
  import type { ConceptMap } from './model';
  import { t, tn } from './i18n.svelte';
  import Dialog from './ui/Dialog.svelte';

  let { onclose }: { onclose: () => void } = $props();

  type Item = { key: string; map?: ConceptMap; from?: string; needsLayout?: boolean; name: string; error?: string; checked: boolean; known: boolean };

  let items = $state<Item[]>([]);
  let text = $state('');
  let group = $state(app.dialogGroup ?? app.lastGroup);
  let busy = $state(false);
  let dragging = $state(false);
  let fileInput: HTMLInputElement;

  const chosen = $derived(items.filter((i) => i.checked && i.map));
  /** Already in the library (same title and sender). */
  const known = (m: ConceptMap, from?: string) => app.library.some((x) => x.title === m.title && (x.receivedFrom ?? '') === (from ?? m.author ?? ''));

  function add(item: Omit<Item, 'checked' | 'known'>) {
    if (items.some((i) => i.key === item.key)) return;
    const k = !!item.map && known(item.map, item.from);
    items = [...items, { ...item, known: k, checked: !!item.map && !k }];
  }

  /** Feedback under the link field. */
  let linkNote = $state<{ text: string; error: boolean } | null>(null);
  let typing: ReturnType<typeof setTimeout> | undefined;

  /**
   * Reads all links in the field and lists their maps. Runs by itself when
   * pasting, while typing (once a link is complete) and when leaving the field;
   * only then (final) does it say that no link was found.
   */
  async function readText(final: boolean) {
    clearTimeout(typing);
    const codes = findSharedCodes(text);
    if (!codes.length) {
      if (final && text.trim()) linkNote = { text: t('No ConceptMappR link found in this text.'), error: true };
      return;
    }
    const before = items.length;
    for (const code of codes) {
      try {
        const s = await decodeShared(code);
        add({ key: `link:${code}`, map: s.map, from: s.from || undefined, name: s.map.title });
      } catch {
        add({ key: `link:${code}`, name: `…${code.slice(-12)}`, error: t('This link could not be read. It may have been cut off; copy the whole link.') });
      }
    }
    const n = items.length - before;
    linkNote = { text: n ? tn(n, '{n} link found', '{n} links found') : t('These links are already in the list.'), error: false };
    text = '';
  }

  /** Progress while reading files or adding maps: done of total. */
  let reading = $state<{ done: number; total: number } | null>(null);
  let adding = $state<{ done: number; total: number } | null>(null);

  async function readFiles(files: File[]) {
    if (!files.length) return;
    reading = { done: 0, total: files.length };
    for (const [i, f] of files.entries()) {
      reading = { done: i, total: files.length };
      try {
        const { map, needsLayout } = await importFile(f);
        add({ key: `file:${f.name}:${f.size}`, map, needsLayout, name: f.name, from: map.author && map.author !== app.user?.name ? map.author : undefined });
      } catch (e) {
        add({ key: `file:${f.name}:${f.size}`, name: f.name, error: (e as Error).message });
      }
    }
    reading = null;
  }

  onMount(() => {
    if (app.pendingShare) {
      const s = app.pendingShare;
      add({ key: `link:pending`, map: s.map, from: s.from || undefined, name: s.map.title });
      app.pendingShare = null;
    }
  });
  // Files dropped anywhere on the app (also while this dialog is open).
  $effect(() => {
    if (!app.pendingFiles.length) return;
    const files = app.pendingFiles;
    app.pendingFiles = [];
    readFiles(files);
  });

  /** Asked once: adding several maps without a group. */
  let askGroup = $state(false);
  let groupField: HTMLInputElement;

  async function addAll(withoutGroup = false) {
    if (chosen.length > 1 && !group.trim() && !withoutGroup) {
      askGroup = true;
      return;
    }
    askGroup = false;
    busy = true;
    adding = { done: 0, total: chosen.length };
    const n = await app.addMaps(
      chosen.map((i) => ({ map: $state.snapshot(i.map!) as ConceptMap, from: i.from, needsLayout: i.needsLayout })),
      group,
      (done, total) => (adding = { done, total }),
    );
    busy = false;
    adding = null;
    if (n) {
      app.notify(group.trim() ? tn(n, '{n} map added to “{group}”', '{n} maps added to “{group}”', { group: group.trim() }) : tn(n, '{n} map added', '{n} maps added'));
      close();
    }
  }

  function close() {
    app.dialogGroup = null;
    onclose();
  }
</script>

<Dialog title={t('Add maps')} onclose={close}>
  <!-- svelte-ignore a11y_no_static_element_interactions -->
  <div
    class="add-sources"
    ondragover={(e) => { e.preventDefault(); dragging = true; }}
    ondragleave={(e) => { if (!e.currentTarget.contains(e.relatedTarget as Node)) dragging = false; }}
    ondrop={(e) => { e.preventDefault(); e.stopPropagation(); dragging = false; readFiles(Array.from(e.dataTransfer?.files ?? [])); }}
  >
    <label class="label" for="add-text">{t('Links')}</label>
    <textarea
      id="add-text"
      class="field"
      rows="3"
      bind:value={text}
      placeholder={t('Paste links here')}
      onpaste={() => setTimeout(() => readText(true), 0)}
      oninput={() => { linkNote = null; clearTimeout(typing); typing = setTimeout(() => readText(false), 500); }}
      onblur={() => readText(true)}
    ></textarea>
    <p class="add-hint" class:error={linkNote?.error}>
      {linkNote ? linkNote.text : t('One or many links, or a whole text that contains them (e.g. several e-mails or a forum thread). The links are found automatically.')}
    </p>

    <div class="add-or"><span>{t('or')}</span></div>

    <div class="file-drop" class:dragging>
      <span>{t('Drop map files here or')}</span>
      <button class="btn small" onclick={() => fileInput.click()}>{t('Choose files…')}</button>
      <small class="muted">{t('Excel, CSV, TSV, TXT, CXL or JSON')}</small>
      <input
        bind:this={fileInput}
        type="file"
        multiple
        hidden
        accept=".csv,.tsv,.txt,.xlsx,.cxl,.json"
        onchange={(e) => { readFiles(Array.from(e.currentTarget.files ?? [])); e.currentTarget.value = ''; }}
      />
    </div>
  </div>

  {#if reading}
    <p class="reading"><span class="spinner dark"></span> {t('Reading {i} of {n}…', { i: reading.done + 1, n: reading.total })}</p>
  {/if}
  {#if items.length}
    <div class="agg-head">
      <span class="label">{t('Found')} <span class="count">{chosen.length}</span></span>
      {#if items.length > 1}
        <button class="btn small" onclick={() => { const all = items.every((i) => !i.map || i.checked); items = items.map((i) => ({ ...i, checked: !!i.map && !all })); }}>
          {items.every((i) => !i.map || i.checked) ? t('None') : t('All')}
        </button>
      {/if}
    </div>
    <ul class="agg-maps add-list">
      {#each items as it, i (it.key)}
        <li class:error={!!it.error}>
          {#if it.map}
            <label class="check">
              <input type="checkbox" bind:checked={items[i].checked} />
              <span class="agg-title">{it.map.title || t('Untitled map')}</span>
              <small class="muted">
                {it.from ? t('from {name}', { name: it.from }) : ''}{it.from ? ' · ' : ''}{tn(it.map.nodes.length, '{n} concept', '{n} concepts')}{it.known ? ` · ${t('already in your maps')}` : ''}
              </small>
            </label>
          {:else}
            <span class="add-error">✕ {it.name}: {it.error}</span>
          {/if}
        </li>
      {/each}
    </ul>
  {/if}

  <label class="label" for="add-group">{t('Group (optional)')}</label>
  <input id="add-group" class="field" class:attention={askGroup} list="add-groups" bind:value={group} bind:this={groupField} oninput={() => (askGroup = false)} placeholder={t('e.g. Class 3a')} />
  <datalist id="add-groups">
    {#each app.groups as g (g)}<option value={g}></option>{/each}
  </datalist>
  <p class="hint">{t('Put the maps of a class into one group to aggregate them later.')}</p>

  {#if askGroup}
    <div class="ask-group" role="alert">
      <span>{t('Add the {n} maps without a group? A group keeps them together and makes them easy to aggregate.', { n: chosen.length })}</span>
      <span class="ask-group-actions">
        <button class="btn small primary" onclick={() => { askGroup = false; groupField.focus(); }}>{t('Choose a group')}</button>
        <button class="btn small" onclick={() => addAll(true)}>{t('Add without group')}</button>
      </span>
    </div>
  {/if}
  {#if adding}
    <div class="progress" role="progressbar" aria-valuemin="0" aria-valuemax={adding.total} aria-valuenow={adding.done}>
      <span style:width="{(adding.done / adding.total) * 100}%"></span>
    </div>
  {/if}

  {#snippet footer()}
    <button class="btn ghost-btn" disabled={busy} onclick={close}>{t('Cancel')}</button>
    <button class="btn primary" disabled={!chosen.length || busy || !!reading} onclick={() => addAll()}>
      {#if adding}
        <span class="spinner"></span> {t('Adding {i} of {n}…', { i: adding.done + 1, n: adding.total })}
      {:else}
        {chosen.length ? tn(chosen.length, 'Add {n} map', 'Add {n} maps') : t('Add maps')}
      {/if}
    </button>
  {/snippet}
</Dialog>
