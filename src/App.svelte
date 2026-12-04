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
    if (e.key === 'Escape' && app.replay) return app.endReplay();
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
    <img src="/logo.png" alt="" class="logo" />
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
          <div class="menu right" role="menu" tabindex="-1" onmouseleave={() => (menu = null)}>
            <button onclick={() => { menu = null; app.exportAs('png'); }}>Image (PNG)</button>
            <button onclick={() => { menu = null; app.exportAs('svg'); }}>Vector image (SVG)</button>
            <hr />
            <button onclick={() => { menu = null; app.exportAs('json'); }}>ConceptMappR (JSON)</button>
            <button onclick={() => { menu = null; app.exportAs('cxl'); }}>CmapTools (CXL)</button>
            <button onclick={() => { menu = null; app.exportAs('csv'); }}>Edge list (CSV)</button>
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
              Your maps are not on a server. Clearing browser data deletes them. Back up to keep them safe or move them to another browser.
              <span class="menu-backup" class:due={backupDue}>Last backup: {backupLabel}</span>
            </div>
            <button onclick={() => { menu = null; app.backupProfile(); }}>Download profile backup</button>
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

{#if app.toast}<div class="toast" class:error={app.toast.error} role={app.toast.error ? 'alert' : 'status'}>{app.toast.msg}</div>{/if}
