<!-- Maps and saved versions, stored in this browser. -->
<script lang="ts">
  import { app } from '../state.svelte';
  import Info from '../ui/Info.svelte';

  let confirm = $state<string | null>(null);
  let openVersion = $state<number | null>(null);
  let fileInput: HTMLInputElement;

  const ago = (t: number) => {
    const s = (Date.now() - t) / 1000;
    if (s < 60) return 'just now';
    if (s < 3600) return `${Math.floor(s / 60)} min ago`;
    if (s < 86400) return `${Math.floor(s / 3600)} h ago`;
    return new Date(t).toLocaleDateString();
  };
</script>

<aside class="library">
  <div class="lib-actions">
    <button class="btn primary" onclick={() => app.newMap()}>+ New map</button>
    <button class="btn" onclick={() => fileInput.click()} title="CSV, TSV, TXT, CXL or JSON">Import…</button>
    <input
      bind:this={fileInput}
      type="file"
      multiple
      hidden
      accept=".csv,.tsv,.txt,.cxl,.json"
      onchange={(e) => { const f = e.currentTarget.files; if (f?.length) app.importFiles(Array.from(f)); e.currentTarget.value = ''; }}
    />
  </div>

  <h3 class="lib-title">My maps</h3>
  <ul class="maps">
    {#each app.library as m (m.id)}
      <li class:active={m.id === app.meta?.id}>
        <button class="map-open" onclick={() => app.open(m.id)}>
          <div class="map-title">{m.title || 'Untitled map'}</div>
          <div class="map-meta">{ago(m.updatedAt)}</div>
        </button>
        <div class="map-actions">
          <button title="Duplicate" onclick={() => app.duplicate(m.id)}>⧉</button>
          {#if confirm === m.id}
            <!-- svelte-ignore a11y_autofocus -->
            <button class="danger" autofocus onclick={() => { app.remove(m.id); confirm = null; }} onblur={() => (confirm = null)}>Delete?</button>
          {:else}
            <button title="Delete" onclick={() => (confirm = m.id)}>🗑</button>
          {/if}
        </div>
      </li>
    {/each}
  </ul>

  {#if app.meta}
  <h3 class="lib-title">
    <span class="section-title">
      Versions
      <Info label="About versions">
        <p>A version is a snapshot of the map you can return to. Changes are saved automatically; versions are only made when you click <b>Save version</b>.</p>
        <p>Click a version to <b>replay</b> the changes since then, <b>compare</b> with it, <b>open</b> it as a separate map, or <b>restore</b> it in place.</p>
      </Info>
    </span>
    <span class="row-tight">
      {#if app.versions.length}
        <button class="btn small" title="Replay: animate how the map changed through all saved versions up to now" aria-label="Replay all versions" onclick={() => app.startReplay([...app.versions.map((v) => v.at), 'now'])}>▶</button>
      {/if}
      <button class="btn small" onclick={() => app.saveVersion()}>Save version</button>
    </span>
  </h3>
  <ul class="versions">
    {#each app.versions as v (v.at)}
      <li class:open={openVersion === v.at}>
        <button class="version-head" aria-expanded={openVersion === v.at} onclick={() => (openVersion = openVersion === v.at ? null : v.at)}>
          <span>{v.name}<br /><small class="muted">{new Date(v.at).toLocaleString()}</small></span>
          <span class="chev">{openVersion === v.at ? '▴' : '▾'}</span>
        </button>
        {#if openVersion === v.at}
          <div class="version-actions">
            <button class="btn small" title="Animate the changes from this version to the current map" onclick={() => app.startReplay([v.at, 'now'])}>▶ Replay changes</button>
            <button class="btn small" title="Compare the current map with this version" onclick={() => app.compareWithVersion(v)}>Compare</button>
            <button class="btn small" title="Open this version as a separate map; the current map stays as it is" onclick={() => app.versionAsMap(v)}>Open as new map</button>
            <button class="btn small ghost-btn" title="Replace the current map with this version (undo with ⌘/Ctrl Z)" onclick={() => app.restoreVersion(v)}>Restore here</button>
          </div>
        {/if}
      </li>
    {:else}
      <li class="muted">Changes are saved automatically. Save a version to keep a snapshot you can return to.</li>
    {/each}
  </ul>
  {/if}
  <p class="lib-note">
    Maps are stored in this browser only, not on a server.
    <button class="link-btn" onclick={() => app.backupProfile()}>Download a backup</button> to keep them safe.
  </p>
</aside>
