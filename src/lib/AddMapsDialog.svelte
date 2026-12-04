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

  async function readText() {
    const codes = findSharedCodes(text);
    if (!codes.length) {
      add({ key: `text:${text.slice(0, 40)}`, name: text.trim().slice(0, 40) || '…', error: t('No ConceptMappR link found in this text.') });
    }
    for (const code of codes) {
      try {
        const s = await decodeShared(code);
        add({ key: `link:${code}`, map: s.map, from: s.from || undefined, name: s.map.title });
      } catch {
        add({ key: `link:${code}`, name: `…${code.slice(-12)}`, error: t('This link could not be read. It may have been cut off; copy the whole link.') });
      }
    }
    text = '';
  }

  async function readFiles(files: File[]) {
    for (const f of files) {
      try {
        const { map, needsLayout } = await importFile(f);
        add({ key: `file:${f.name}:${f.size}`, map, needsLayout, name: f.name, from: map.author && map.author !== app.user?.name ? map.author : undefined });
      } catch (e) {
        add({ key: `file:${f.name}:${f.size}`, name: f.name, error: (e as Error).message });
      }
    }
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

  async function addAll() {
    busy = true;
    const n = await app.addMaps(
      chosen.map((i) => ({ map: $state.snapshot(i.map!) as ConceptMap, from: i.from, needsLayout: i.needsLayout })),
      group,
    );
    busy = false;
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
    class="add-drop"
    class:dragging
    ondragover={(e) => { e.preventDefault(); dragging = true; }}
    ondragleave={() => (dragging = false)}
    ondrop={(e) => { e.preventDefault(); e.stopPropagation(); dragging = false; readFiles(Array.from(e.dataTransfer?.files ?? [])); }}
  >
    <label class="label" for="add-text">{t('Links')}</label>
    <textarea
      id="add-text"
      class="field"
      rows="3"
      bind:value={text}
      placeholder={t('Paste one or many links, or a whole text that contains them (e.g. several e-mails or a forum thread)')}
      onpaste={() => setTimeout(readText, 0)}
    ></textarea>
    <div class="add-row">
      <button class="btn small" disabled={!text.trim()} onclick={readText}>{t('Find links')}</button>
      <span class="muted">{t('or')}</span>
      <button class="btn small" onclick={() => fileInput.click()}>{t('Choose files…')}</button>
      <span class="muted">{t('or drop files here')}</span>
      <input
        bind:this={fileInput}
        type="file"
        multiple
        hidden
        accept=".csv,.tsv,.txt,.cxl,.json"
        onchange={(e) => { readFiles(Array.from(e.currentTarget.files ?? [])); e.currentTarget.value = ''; }}
      />
    </div>
  </div>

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
  <input id="add-group" class="field" list="add-groups" bind:value={group} placeholder={t('e.g. Class 3a')} />
  <datalist id="add-groups">
    {#each app.groups as g (g)}<option value={g}></option>{/each}
  </datalist>
  <p class="hint">{t('Put the maps of a class into one group to aggregate them later.')}</p>

  {#snippet footer()}
    <button class="btn ghost-btn" onclick={close}>{t('Cancel')}</button>
    <button class="btn primary" disabled={!chosen.length || busy} onclick={addAll}>
      {chosen.length ? tn(chosen.length, 'Add {n} map', 'Add {n} maps') : t('Add maps')}
    </button>
  {/snippet}
</Dialog>
