<script lang="ts">
  import { untrack } from 'svelte';
  import { SvelteFlowProvider } from '@xyflow/svelte';
  import { app, type Panel } from './lib/state.svelte';
  import type { LayoutKind } from './lib/layout';
  import { CANVAS_STYLES, type CanvasStyle } from './lib/model';
  import Canvas from './lib/Canvas.svelte';
  import Library from './lib/panels/Library.svelte';
  import StylePanel from './lib/panels/StylePanel.svelte';
  import AnalyzePanel from './lib/panels/AnalyzePanel.svelte';
  import ComparePanel from './lib/panels/ComparePanel.svelte';
  import AssistantPanel from './lib/panels/AssistantPanel.svelte';
  import Login from './lib/Login.svelte';
  import Logo from './lib/ui/Logo.svelte';

  let canvas = $state<ReturnType<typeof Canvas>>();
  let menu = $state<null | 'layout' | 'view' | 'export' | 'user'>(null);

  const tabs: [Panel, string][] = [['style', 'Properties'], ['analyze', 'Analyze'], ['compare', 'Compare'], ['assistant', 'Assistant']];
  const styles = Object.entries(CANVAS_STYLES) as [CanvasStyle, (typeof CANVAS_STYLES)[CanvasStyle]][];
  const layouts: [LayoutKind, string][] = [['organic', 'Organic'], ['hierarchical', 'Hierarchical (top-down)'], ['grid', 'Grid']];

  // Keep "Show on map" suggestions in sync with the comparison settings.
  $effect(() => {
    const c = app.comparison;
    untrack(() => {
      if (c && app.showingMissing) app.showMissing(false);
    });
  });

  // Autosave: 600 ms after the last change.
  $effect(() => {
    void app.current;
    if (app.replay || !app.needsSave()) return;
    if (app.saveState !== 'error') app.saveState = 'saving'; // keep the error visible until a save succeeds
    const t = setTimeout(() => app.flush(), 600);
    return () => clearTimeout(t);
  });

  // Undo history: snapshot 250 ms after the last change (not while dragging).
  $effect(() => {
    const s = app.snapshotKey;
    if (!app.meta || app.dragging || app.replay) return;
    const t = setTimeout(() => app.recordHistory(s), 250);
    return () => clearTimeout(t);
  });

  // Colour palette preview (temporary): try several palettes, remembered in this browser.
  const PALETTES = [['ocean', 'Ocean', '#2563eb'], ['plum', 'Plum', '#7c3aed'], ['coral', 'Coral', '#e0533a'], ['citrus', 'Citrus', '#4f46e5'], ['mint', 'Mint', '#0d9488']] as const;
  let palette = $state((() => { try { return localStorage.getItem('conceptmappr:palette') ?? 'ocean'; } catch { return 'ocean'; } })());
  $effect(() => {
    document.documentElement.dataset.palette = palette;
    try { localStorage.setItem('conceptmappr:palette', palette); } catch { /* ignore */ }
  });

  const DAY = 86_400_000;
  const backupAge = $derived(app.user?.lastBackup ? Math.floor((Date.now() - app.user.lastBackup) / DAY) : null);
  // Remind people to back up when maps changed since the last backup and it's been a week.
  const backupDue = $derived.by(() => {
    const u = app.user;
    if (!u) return false;
    const since = u.lastBackup ?? 0;
    return app.library.some((m) => m.updatedAt > since) && Date.now() - (u.lastBackup ?? u.createdAt) > 7 * DAY;
  });
  const backupLabel = $derived(backupAge === null ? 'never' : backupAge === 0 ? 'today' : backupAge === 1 ? 'yesterday' : `${backupAge} days ago`);

  function onbeforeunload(e: BeforeUnloadEvent) {
    app.flush();
    // Saving is asynchronous: if anything is not stored yet, ask the browser to warn.
    if (app.user && app.saveState !== 'saved') {
      e.preventDefault();
      e.returnValue = '';
    }
  }

  // Storage errors nobody caught: show them instead of failing silently.
  function onunhandledrejection(e: PromiseRejectionEvent) {
    const err = e.reason as Error | undefined;
    app.notify(`Something went wrong: ${err?.message || String(e.reason)}`, true);
  }

  function onkeydown(e: KeyboardEvent) {
    if (app.replay && !(e.target as HTMLElement).closest('input, textarea, select')) {
      if (e.key === 'Escape') return app.endReplay();
      if (e.key === 'ArrowRight') { e.preventDefault(); return app.stepReplay(1); }
      if (e.key === 'ArrowLeft') { e.preventDefault(); return app.stepReplay(-1); }
      if (e.key === ' ') { e.preventDefault(); return app.replay.playing ? app.pauseReplay() : app.playReplay(); }
    }
    if (!app.meta || app.replay || (e.target as HTMLElement).closest('input, textarea, select, [contenteditable="true"]')) return;
    const mod = e.metaKey || e.ctrlKey;
    const k = e.key.toLowerCase();
    if (mod && k === 'z') { e.preventDefault(); if (e.shiftKey) app.redo(); else app.undo(); }
    else if (mod && k === 'y') { e.preventDefault(); app.redo(); }
    else if (mod && k === 'c') app.copy();
    else if (mod && k === 'v') app.paste();
    else if (mod && k === 'd') { e.preventDefault(); app.copy(); app.paste(); }
    else if (!mod && k === 'n' && canvas) { e.preventDefault(); app.addNodeAt(canvas.center()); }
    else if (!mod && k === 'enter') {
      const sel = [...app.selectedNodes, ...app.selectedEdges];
      if (sel.length === 1) { e.preventDefault(); app.editingId = sel[0].id; }
    }
  }
</script>

<svelte:window {onkeydown} {onbeforeunload} {onunhandledrejection} />

{#if !app.user}
  <Login />
{:else}
{#if app.loading}
  <div class="loading">Loading…</div>
{/if}

<div class="app" class:no-sidebar={!app.sidebar} hidden={app.loading}>
  <header class="topbar">
    <button class="icon-btn" title="Toggle map library" onclick={() => (app.sidebar = !app.sidebar)}>☰</button>
    <span class="brand" title="ConceptMappR"><Logo size={26} /></span>
    {#if app.meta}
      <input class="title-input" aria-label="Map title" value={app.meta.title} oninput={(e) => app.setMeta({ title: e.currentTarget.value })} />
    {/if}
    {#if app.meta}
    <span
      class="save-state {app.saveState}"
      title={app.saveState === 'error' ? app.saveError : 'Maps are stored in this browser on this device only, not on a server.'}
    >{app.saveState === 'saving' ? 'Saving…' : app.saveState === 'error' ? 'Not saved' : 'Saved in this browser'}</span>
    {/if}
    <div class="toolbar">
      {#if app.meta && !app.replay}
      <button class="btn" title="Add concept (N)" onclick={() => canvas && app.addNodeAt(canvas.center())}>+ Concept</button>
      <button class="icon-btn" title="Undo (⌘/Ctrl Z)" onclick={() => app.undo()}>↶</button>
      <button class="icon-btn" title="Redo (⇧⌘/Ctrl Z)" onclick={() => app.redo()}>↷</button>
      <div class="menu-wrap">
        <button class="btn" onclick={() => (menu = menu === 'layout' ? null : 'layout')}>Layout ▾</button>
        {#if menu === 'layout'}
          <div class="menu" role="menu" tabindex="-1" onmouseleave={() => (menu = null)}>
            {#each layouts as [kind, label] (kind)}
              <button onclick={() => { menu = null; app.autoLayout(kind); }}>{label}</button>
            {/each}
          </div>
        {/if}
      </div>
      {/if}
      <div class="menu-wrap">
        <button class="btn" onclick={() => (menu = menu === 'view' ? null : 'view')}>View ▾</button>
        {#if menu === 'view'}
          <div class="menu" role="menu" tabindex="-1" onmouseleave={() => (menu = null)}>
            {#each styles as [key, s] (key)}
              <button class="menu-check" role="menuitemradio" aria-checked={app.canvasStyle === key} onclick={() => { menu = null; app.setCanvasStyle(key); }}>
                <span class="check-mark">{app.canvasStyle === key ? '✓' : ''}</span>
                <span><span class="menu-label">{s.label}</span><span class="menu-hint">{s.hint}</span></span>
              </button>
            {/each}
          </div>
        {/if}
      </div>
      {#if app.meta && !app.replay}
      <div class="menu-wrap">
        <button class="btn" onclick={() => (menu = menu === 'export' ? null : 'export')}>Export ▾</button>
        {#if menu === 'export'}
          <div class="menu right export-menu" role="menu" tabindex="-1" onmouseleave={() => (menu = null)}>
            <div class="menu-info"><strong>Export this map</strong>Save the open map as a file, to use elsewhere or send to someone.</div>
            <span class="menu-group">Picture</span>
            <button onclick={() => { menu = null; app.exportAs('png'); }}>Image (PNG)</button>
            <button onclick={() => { menu = null; app.exportAs('svg'); }}>Vector image (SVG)</button>
            <span class="menu-group">Data</span>
            <button onclick={() => { menu = null; app.exportAs('json'); }}>
              <span class="menu-label">ConceptMappR map (JSON)</span><span class="menu-hint">Open again with Import…</span>
            </button>
            <button onclick={() => { menu = null; app.exportAs('cxl'); }}>CmapTools (CXL)</button>
            <button onclick={() => { menu = null; app.exportAs('csv'); }}>Edge list (CSV)</button>
            <hr />
            <button class="menu-aside" onclick={() => { menu = 'user'; }}>
              <span class="menu-label">Back up all maps instead…</span><span class="menu-hint">The profile backup is in the profile menu</span>
            </button>
          </div>
        {/if}
      </div>
      {/if}
      <div class="menu-wrap">
        <button class="user-chip" class:due={backupDue} title={backupDue ? `${app.user.name}: time for a backup` : app.user.name} onclick={() => (menu = menu === 'user' ? null : 'user')}>
          <span class="avatar small" style:background={app.user.color}>{app.user.name.split(/\s+/).slice(0, 2).map((w) => w[0]?.toUpperCase()).join('')}</span>
          <span class="user-name">{app.user.name}</span>
        </button>
        {#if menu === 'user'}
          <div class="menu right" role="menu" tabindex="-1" onmouseleave={() => (menu = null)}>
            <div class="menu-info">
              <strong>Stored in this browser only</strong>
              Your maps are not on a server. Clearing browser data deletes them. A backup keeps them safe and moves them to another browser.
              <span class="menu-backup" class:due={backupDue}>Last backup: {backupLabel}</span>
            </div>
            <button onclick={() => { menu = null; app.backupProfile(); }}>
              <span class="menu-label">Back up profile</span><span class="menu-hint">All {app.library.length} map{app.library.length === 1 ? '' : 's'} and their versions in one file. Restore it on the profile screen.</span>
            </button>
            <hr />
            <button onclick={() => { menu = null; app.logout(); }}>Switch profile</button>
          </div>
        {/if}
      </div>
    </div>
  </header>

  {#if app.sidebar}<Library />{/if}

  <SvelteFlowProvider>
    <Canvas bind:this={canvas} />
  </SvelteFlowProvider>

  <aside class="sidepanel">
    <nav class="tabs">
      {#each tabs as [key, label] (key)}
        <button class:active={app.panel === key} onclick={() => (app.panel = key)}>{label}</button>
      {/each}
    </nav>
    {#if !app.meta}<p class="panel-empty">Open or create a map to see its properties, analysis and comparison.</p>
    {:else if app.panel === 'style'}<StylePanel />
    {:else if app.panel === 'analyze' && app.measures}<AnalyzePanel />
    {:else if app.panel === 'compare'}<ComparePanel />
    {:else if app.panel === 'assistant' && app.meta}
      {#key app.meta.id}<AssistantPanel />{/key}
    {/if}
  </aside>
</div>
{/if}

{#if app.user && app.saveState === 'error'}
  <div class="save-banner" role="alert">
    <span><strong>Your latest changes are not saved.</strong> {app.saveError}</span>
    <button class="btn small" onclick={() => app.flush()}>Retry</button>
    <button class="btn small" onclick={() => app.exportAs('json')} title="Keep a copy of this map as a file">Download map</button>
  </div>
{/if}

<div class="design-picker" role="radiogroup" aria-label="Colors (preview)">
  <span class="dp-label">Colors</span>
  {#each PALETTES as [key, label, color] (key)}
    <button class:active={palette === key} role="radio" aria-checked={palette === key} onclick={() => (palette = key)}>
      <span class="sw" style:background={color}></span>{label}
    </button>
  {/each}
</div>

{#if app.toast}<div class="toast" class:error={app.toast.error} role={app.toast.error ? 'alert' : 'status'}>{app.toast.msg}</div>{/if}
