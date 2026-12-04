<!-- Maps and saved versions, stored in this browser. -->
<script lang="ts">
  import { app } from '../state.svelte';
  import Info from '../ui/Info.svelte';
  import { fmtDate, t } from '../i18n.svelte';

  let confirm = $state<string | null>(null);
  let openVersion = $state<number | null>(null);
  let fileInput: HTMLInputElement;

  const ago = (at: number) => {
    const s = (Date.now() - at) / 1000;
    if (s < 60) return t('just now');
    if (s < 3600) return t('{n} min ago', { n: Math.floor(s / 60) });
    if (s < 86400) return t('{n} h ago', { n: Math.floor(s / 3600) });
    return fmtDate(at, { dateStyle: 'medium' });
  };
</script>

<aside class="library">
  <div class="lib-actions">
    <button class="btn primary" onclick={() => app.newMap()}>+ {t('New map')}</button>
    <button class="btn" onclick={() => fileInput.click()} title={t('Add map files: CSV, TSV, TXT, CXL or JSON')}>{t('Import…')}</button>
    <input
      bind:this={fileInput}
      type="file"
      multiple
      hidden
      accept=".csv,.tsv,.txt,.cxl,.json"
      onchange={(e) => { const f = e.currentTarget.files; if (f?.length) app.importFiles(Array.from(f)); e.currentTarget.value = ''; }}
    />
  </div>

  <h3 class="lib-title">{t('My maps')}</h3>
  <ul class="maps">
    {#each app.library as m (m.id)}
      <li class:active={m.id === app.meta?.id}>
        <button class="map-open" onclick={() => app.open(m.id)}>
          <div class="map-title">{m.title || t('Untitled map')}</div>
          <div class="map-meta">{ago(m.updatedAt)}</div>
        </button>
        <div class="map-actions">
          <button title={t('Duplicate')} onclick={() => app.duplicate(m.id)}>⧉</button>
          {#if confirm === m.id}
            <!-- svelte-ignore a11y_autofocus -->
            <button class="danger" autofocus onclick={() => { app.remove(m.id); confirm = null; }} onblur={() => (confirm = null)}>{t('Delete?')}</button>
          {:else}
            <button title={t('Delete')} onclick={() => (confirm = m.id)}>🗑</button>
          {/if}
        </div>
      </li>
    {/each}
  </ul>

  {#if app.meta}
  <h3 class="lib-title">
    <span class="section-title">
      {t('Versions')}
      <Info label={t('About “{title}”', { title: t('Versions') })}>
        <p>{@html t('A version is a snapshot of the map you can return to. Changes are saved automatically; versions are only made when you click <b>Save version</b>.')}</p>
        <p>{@html t('Click a version to <b>replay</b> the changes since then, <b>compare</b> with it, <b>open</b> it as a separate map, or <b>restore</b> it in place.')}</p>
      </Info>
    </span>
    <span class="row-tight">
      {#if app.versions.length}
        <button class="btn small" title={t('Replay: animate how the map changed through all saved versions up to now')} aria-label={t('Replay all versions')} onclick={() => app.startReplay([...app.versions.map((v) => v.at), 'now'])}>▶</button>
      {/if}
      <button class="btn small" onclick={() => app.saveVersion()}>{t('Save version')}</button>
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
