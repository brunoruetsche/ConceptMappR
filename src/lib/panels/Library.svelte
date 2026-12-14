<!-- Maps and saved versions, stored in this browser. -->
<script lang="ts">
  import { app } from '../state.svelte';
  import Info from '../ui/Info.svelte';
  import Dialog from '../ui/Dialog.svelte';
  import { fmtDate, t, tn } from '../i18n.svelte';

  let confirm = $state<string | null>(null);
  let openVersion = $state<number | null>(null);
  /** Version whose deletion is being confirmed. */
  let confirmVersion = $state<number | null>(null);
  let addMenu = $state(false);
  /** Map whose "move to group" panel is open. */
  let moving = $state<string | null>(null);
  let newGroup = $state('');
  /** Group whose ⋯ menu is open, and group being renamed. */
  let groupMenu = $state<string | null>(null);
  let renaming = $state<string | null>(null);
  let renameTo = $state('');
  /** Map being renamed in the list, and its new title. */
  let renamingMap = $state<string | null>(null);
  let mapTitle = $state('');
  let collapsed = $state<string[]>([]);
  let creating = $state(false);
  /** Group whose removal is being confirmed. */
  let removing = $state<string | null>(null);
  let createName = $state('');
  /** Group (or '' = without group) a dragged map is over. */
  let dropTarget = $state<string | null>(null);
  const MAP_TYPE = 'application/x-conceptmappr-map';

  function dragMap(e: DragEvent, id: string) {
    e.dataTransfer?.setData(MAP_TYPE, id);
    if (e.dataTransfer) e.dataTransfer.effectAllowed = 'move';
  }
  /** Drop target for maps (move into the group) and files (add into the group). */
  const dropZone = (g: string) => ({
    ondragover: (e: DragEvent) => {
      const types = e.dataTransfer?.types ?? [];
      if (!types.includes(MAP_TYPE) && !types.includes('Files')) return;
      e.preventDefault();
      e.stopPropagation();
      dropTarget = g;
    },
    ondragleave: () => (dropTarget = null),
    ondrop: (e: DragEvent) => {
      dropTarget = null;
      const id = e.dataTransfer?.getData(MAP_TYPE);
      const files = Array.from(e.dataTransfer?.files ?? []);
      if (!id && !files.length) return;
      e.preventDefault();
      e.stopPropagation();
      if (id) app.setGroup([id], g || undefined);
      else {
        app.dialogGroup = g || null;
        app.pendingFiles = files;
        app.dialog = 'add';
      }
    },
  });

  /** Closes the confirmation and removes the group, keeping or deleting its maps. */
  function confirmRemove(keepMaps: boolean) {
    const g = removing;
    removing = null;
    if (!g) return;
    if (keepMaps) app.ungroup(g);
    else app.removeGroupWithMaps(g);
  }

  async function createGroup() {
    const g = createName.trim();
    creating = false;
    createName = '';
    if (g) await app.createGroup(g);
  }

  function addToGroup(g: string) {
    groupMenu = null;
    app.dialogGroup = g;
    app.dialog = 'add';
  }

  const ago = (at: number) => {
    const s = (Date.now() - at) / 1000;
    if (s < 60) return t('just now');
    if (s < 3600) return t('{n} min ago', { n: Math.floor(s / 60) });
    if (s < 86400) return t('{n} h ago', { n: Math.floor(s / 3600) });
    return fmtDate(at, { dateStyle: 'medium' });
  };

  const ungrouped = $derived(app.library.filter((m) => !m.group));
  const inGroup = (g: string) => app.library.filter((m) => m.group === g);
  const toggle = (g: string) => (collapsed = collapsed.includes(g) ? collapsed.filter((x) => x !== g) : [...collapsed, g]);

  async function moveTo(id: string, group: string | undefined) {
    moving = null;
    newGroup = '';
    await app.setGroup([id], group);
  }

  function aggregateGroup(g: string) {
    groupMenu = null;
    app.dialogGroup = g;
    app.dialog = 'aggregate';
  }

  function startMapRename(m: { id: string; title: string }) {
    moving = null;
    confirm = null;
    renamingMap = m.id;
    mapTitle = m.title;
  }

  async function renameMap(id: string) {
    const to = mapTitle.trim();
    renamingMap = null;
    if (to) await app.renameMap(id, to);
  }

  async function rename(from: string) {
    const to = renameTo.trim();
    renaming = null;
    if (to && to !== from) await app.renameGroup(from, to);
  }
</script>

<aside class="library">
  <div class="menu-wrap lib-add">
    <button class="btn primary" aria-expanded={addMenu} onclick={() => (addMenu = !addMenu)}>+ {t('New map')} ▾</button>
    {#if addMenu}
      <div class="menu" role="menu" tabindex="-1" onmouseleave={() => (addMenu = false)}>
        <button onclick={() => { addMenu = false; app.newMap(); }}>
          <span class="menu-label">{t('Empty map')}</span><span class="menu-hint">{t('Start from scratch')}</span>
        </button>
        <button onclick={() => { addMenu = false; app.dialogGroup = null; app.dialog = 'add'; }}>
          <span class="menu-label">{t('From files or links…')}</span><span class="menu-hint">{t('One or many: map files, or links someone sent you')}</span>
        </button>
        <hr />
        <button disabled={app.library.length < 2} onclick={() => { addMenu = false; app.dialogGroup = null; app.dialog = 'aggregate'; }}>
          <span class="menu-label">{t('Aggregate maps…')}</span><span class="menu-hint">{t('Combine several maps into one, e.g. those of a class')}</span>
        </button>
      </div>
    {/if}
  </div>

  {#snippet mapItem(m: (typeof app.library)[number])}
    <li class:active={m.id === app.meta?.id} draggable={renamingMap !== m.id} ondragstart={(e) => dragMap(e, m.id)} title={app.groups.length ? t('Drag onto a group to move it there') : undefined}>
      {#if renamingMap === m.id}
        <form class="map-rename" onsubmit={(e) => { e.preventDefault(); renameMap(m.id); }}>
          <!-- svelte-ignore a11y_autofocus -->
          <input class="field" aria-label={t('Map title')} bind:value={mapTitle} autofocus onfocus={(e) => e.currentTarget.select()} onkeydown={(e) => { if (e.key === 'Escape') renamingMap = null; }} />
          <span class="group-rename-actions">
            <button class="btn small primary" type="submit" disabled={!mapTitle.trim()}>{t('Save')}</button>
            <button class="btn small ghost-btn" type="button" onclick={() => (renamingMap = null)}>{t('Cancel')}</button>
          </span>
        </form>
      {:else}
      <button class="map-open" onclick={() => app.open(m.id)} ondblclick={() => startMapRename(m)} oncontextmenu={(e) => { e.preventDefault(); startMapRename(m); }}>
        <div class="map-title" title={m.title || t('Untitled map')}>{m.title || t('Untitled map')}</div>
        <div class="map-meta">
          {#if m.aggregate}<span class="map-tag">{t('Aggregated · {n} maps', { n: m.aggregate })}</span>{:else if m.receivedFrom}<span class="map-tag">{t('from {name}', { name: m.receivedFrom })}</span>{/if}
          {ago(m.updatedAt)}
        </div>
      </button>
      <div class="map-actions">
        <button title={t('Rename (or double-click the title)')} aria-label={t('Rename')} onclick={() => startMapRename(m)}>✎</button>
        <button title={t('Move to group')} aria-label={t('Move to group')} onclick={() => { moving = moving === m.id ? null : m.id; newGroup = ''; }}>⤷</button>
        <button title={t('Duplicate')} onclick={() => app.duplicate(m.id)}>⧉</button>
        {#if confirm === m.id}
          <!-- svelte-ignore a11y_autofocus -->
          <button class="danger" autofocus onclick={() => { app.remove(m.id); confirm = null; }} onblur={() => (confirm = null)}>{t('Delete?')}</button>
        {:else}
          <button title={t('Delete')} onclick={() => (confirm = m.id)}>🗑</button>
        {/if}
      </div>
      {/if}
      {#if moving === m.id}
        <div class="move-panel">
          <span class="move-title">{t('Move to group')}</span>
          {#each app.groups as g (g)}
            <button class="move-opt" class:current={m.group === g} onclick={() => moveTo(m.id, g)}>{g}</button>
          {/each}
          {#if m.group}<button class="move-opt muted" onclick={() => moveTo(m.id, undefined)}>{t('No group')}</button>{/if}
          <form class="move-new" onsubmit={(e) => { e.preventDefault(); if (newGroup.trim()) moveTo(m.id, newGroup); }}>
            <input class="field" placeholder={t('New group, e.g. Class 3a')} bind:value={newGroup} />
            <button class="btn small" type="submit" disabled={!newGroup.trim()}>{t('Add')}</button>
          </form>
          <button class="btn small ghost-btn move-cancel" onclick={() => (moving = null)}>{t('Cancel')}</button>
        </div>
      {/if}
    </li>
  {/snippet}

  <h3 class="lib-title">
    {t('My maps')}
    <button class="btn small" title={t('Groups keep maps together, e.g. those of a class')} onclick={() => { creating = !creating; createName = ''; }}>+ {t('Group')}</button>
  </h3>
  {#if creating}
    <form class="move-new group-create" onsubmit={(e) => { e.preventDefault(); createGroup(); }}>
      <!-- svelte-ignore a11y_autofocus -->
      <input class="field" placeholder={t('New group, e.g. Class 3a')} bind:value={createName} autofocus onkeydown={(e) => { if (e.key === 'Escape') creating = false; }} />
      <button class="btn small primary" type="submit" disabled={!createName.trim()}>{t('Add')}</button>
      <button class="btn small ghost-btn" type="button" onclick={() => (creating = false)}>{t('Cancel')}</button>
    </form>
  {/if}
  {#each app.groups as g (g)}
    {@const maps = inGroup(g)}
    <div class="group" class:drop={dropTarget === g} {...dropZone(g)}>
      <div class="group-head">
        {#if renaming === g}
          <form class="group-rename" onsubmit={(e) => { e.preventDefault(); rename(g); }}>
            <!-- svelte-ignore a11y_autofocus -->
            <input class="field" bind:value={renameTo} autofocus onkeydown={(e) => { if (e.key === 'Escape') renaming = null; }} />
            <span class="group-rename-actions">
              <button class="btn small primary" type="submit" disabled={!renameTo.trim()}>{t('Save')}</button>
              <button class="btn small ghost-btn" type="button" onclick={() => (renaming = null)}>{t('Cancel')}</button>
            </span>
          </form>
        {:else}
          <button class="group-toggle" aria-expanded={!collapsed.includes(g)} onclick={() => toggle(g)}>
            <span class="chev">{collapsed.includes(g) ? '▸' : '▾'}</span>
            <svg class="folder" width="16" height="16" viewBox="0 0 16 16" aria-hidden="true">
              {#if collapsed.includes(g)}
                <path d="M1.5 4.2c0-.9.7-1.6 1.6-1.6h3l1.5 1.6h5.3c.9 0 1.6.7 1.6 1.6v6.3c0 .9-.7 1.6-1.6 1.6H3.1c-.9 0-1.6-.7-1.6-1.6z" fill="currentColor" />
              {:else}
                <path d="M1.5 4.2c0-.9.7-1.6 1.6-1.6h3l1.5 1.6h5.3c.9 0 1.6.7 1.6 1.6v.8H4.3c-.7 0-1.3.4-1.5 1.1L1.5 11.5z" fill="currentColor" opacity="0.55" />
                <path d="M3 7.2c.2-.5.6-.8 1.1-.8h10.2c.6 0 1 .6.8 1.1l-1.5 4.6c-.2.5-.6.8-1.1.8H2.1c-.6 0-1-.6-.8-1.1z" fill="currentColor" />
              {/if}
            </svg>
            <span class="group-name">{g}</span>
            <span class="count zero">{maps.length}</span>
          </button>
          <div class="menu-wrap">
            <button class="group-more" title={t('Group actions')} aria-label={t('Group actions')} onclick={() => (groupMenu = groupMenu === g ? null : g)}>⋯</button>
            {#if groupMenu === g}
              <div class="menu right" role="menu" tabindex="-1" onmouseleave={() => (groupMenu = null)}>
                <button onclick={() => { groupMenu = null; app.newMap(g); }}>{t('New map in this group')}</button>
                <button onclick={() => addToGroup(g)}>{t('Add files or links to this group…')}</button>
                <hr />
                <button disabled={maps.filter((m) => !m.aggregate).length < 2} onclick={() => aggregateGroup(g)}>{t('Aggregate this group…')}</button>
                <hr />
                <button onclick={() => { groupMenu = null; renaming = g; renameTo = g; }}>{t('Rename group')}</button>
                <button onclick={() => { groupMenu = null; if (maps.length) removing = g; else app.ungroup(g); }}>{t('Remove group')}</button>
              </div>
            {/if}
          </div>
        {/if}
      </div>
      {#if !collapsed.includes(g)}
        <ul class="maps">
          {#each maps as m (m.id)}{@render mapItem(m)}{:else}<li class="group-empty muted">{t('Empty: drag maps here, or use ⋯')}</li>{/each}
        </ul>
      {/if}
    </div>
  {/each}
  {#if ungrouped.length || app.groups.length}
    <div class="ungrouped" class:drop={dropTarget === ''} {...dropZone('')}>
      {#if app.groups.length}<div class="group-head plain"><span class="group-name muted">{t('Without group')}</span></div>{/if}
      <ul class="maps">
        {#each ungrouped as m (m.id)}{@render mapItem(m)}{/each}
      </ul>
    </div>
  {/if}

  {#if app.meta}
  <h3 class="lib-title">
    <span class="section-title">
      {t('Versions')}
      <Info label={t('About “{title}”', { title: t('Versions') })}>
        <p>{@html t('A version is a snapshot of the map you can return to. Changes are saved automatically; versions are only made when you click <b>Save version</b>.')}</p>
        <p>{@html t('Click a version to <b>replay</b> the changes since then, <b>compare</b> with it, <b>open</b> it as a separate map, <b>restore</b> it in place, or <b>delete</b> it.')}</p>
      </Info>
    </span>
    <span class="row-tight">
      {#if app.versions.length}
        <button class="btn small" title={t('Replay: animate how the map changed through all saved versions up to now')} aria-label={t('Replay all versions')} onclick={() => app.startReplay([...app.versions.map((v) => v.at), 'now'])}>▶</button>
      {/if}
      <button class="btn small" disabled={!!app.replay} title={app.replay ? t('Not while a replay is open') : undefined} onclick={() => app.saveVersion()}>{t('Save version')}</button>
    </span>
  </h3>
  <ul class="versions">
    {#each app.versions as v (v.at)}
      <li class:open={openVersion === v.at}>
        <button class="version-head" aria-expanded={openVersion === v.at} onclick={() => (openVersion = openVersion === v.at ? null : v.at)}>
          <span>{app.versionLabel(v)}<br /><small class="muted">{fmtDate(v.at)}</small></span>
          <span class="chev">{openVersion === v.at ? '▴' : '▾'}</span>
        </button>
        {#if openVersion === v.at}
          <div class="version-actions">
            <button class="btn small" title={t('Animate the changes from this version to the current map')} onclick={() => app.startReplay([v.at, 'now'])}>▶ {t('Replay changes')}</button>
            <button class="btn small" title={t('Compare the current map with this version')} onclick={() => app.compareWithVersion(v)}>{t('Compare')}</button>
            <button class="btn small" title={t('Open this version as a separate map; the current map stays as it is')} onclick={() => app.versionAsMap(v)}>{t('Open as new map')}</button>
            <button class="btn small ghost-btn" title={t('Replace the current map with this version (undo with ⌘/Ctrl Z)')} onclick={() => app.restoreVersion(v)}>{t('Restore here')}</button>
            {#if confirmVersion === v.at}
              <!-- svelte-ignore a11y_autofocus -->
              <button class="btn small danger-btn" autofocus onclick={() => { confirmVersion = null; openVersion = null; app.deleteVersion(v); }} onblur={() => (confirmVersion = null)}>{t('Delete version?')}</button>
            {:else}
              <button class="btn small ghost-btn" disabled={!!app.replay} title={app.replay ? t('Not while a replay is open') : t('Delete this version; the map stays as it is. This cannot be undone.')} onclick={() => (confirmVersion = v.at)}>{t('Delete')}</button>
            {/if}
          </div>
        {/if}
      </li>
    {:else}
      <li class="muted">{t('Changes are saved automatically. Save a version to keep a snapshot you can return to.')}</li>
    {/each}
  </ul>
  {/if}
  <p class="lib-note">
    {t('Maps are stored in this browser only, not on a server.')}
    <button class="link-btn" onclick={() => app.backupProfile()}>{t('Download a backup to keep them safe.')}</button>
  </p>
</aside>

{#if removing}
  {@const g = removing}
  {@const n = inGroup(g).length}
  <Dialog title={t('Remove group “{group}”', { group: g })} onclose={() => (removing = null)}>
    <p class="dialog-lead">{tn(n, 'The group contains {n} map. What should happen to it?', 'The group contains {n} maps. What should happen to them?')}</p>
    {#snippet footer()}
      <button class="btn ghost-btn" onclick={() => (removing = null)}>{t('Cancel')}</button>
      <button class="btn danger-btn" title={t('This cannot be undone.')} onclick={() => confirmRemove(false)}>
        {tn(n, 'Delete the map too', 'Delete all {n} maps too')}
      </button>
      <button class="btn primary" title={t('The maps stay, without a group')} onclick={() => confirmRemove(true)}>{t('Keep the maps')}</button>
    {/snippet}
  </Dialog>
{/if}
