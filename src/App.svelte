<script lang="ts">
  import { backupDue as backupDue_, DAY, snooze, snoozedUntil } from './lib/backup';
  import { onMount, untrack } from 'svelte';
  import { SvelteFlowProvider } from '@xyflow/svelte';
  import { app, isNarrow, type Panel } from './lib/state.svelte';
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
  import Icon from './lib/ui/Icon.svelte';
  import { LANGS, lang, setLang, t, tn } from './lib/i18n.svelte';
  import { decodeShared, sharedCodeInUrl } from './lib/share';
  import SendDialog from './lib/SendDialog.svelte';
  import AddMapsDialog from './lib/AddMapsDialog.svelte';
  import AggregateDialog from './lib/AggregateDialog.svelte';

  let canvas = $state<ReturnType<typeof Canvas>>();
  let menu = $state<null | 'layout' | 'view' | 'export' | 'user'>(null);

  // On narrow screens the library and the side panel both cover the canvas: show one at a time.
  function toggleLibrary() {
    app.sidebar = !app.sidebar;
    if (app.sidebar && isNarrow()) app.panelOpen = false;
  }
  function togglePanel() {
    app.panelOpen = !app.panelOpen;
    if (app.panelOpen && isNarrow()) app.sidebar = false;
  }

  const tabs = $derived<[Panel, string][]>([['style', t('Properties')], ['analyze', t('Analyze')], ['compare', t('Compare')], ['assistant', t('Assistant')]]);
  const styles = Object.entries(CANVAS_STYLES) as [CanvasStyle, (typeof CANVAS_STYLES)[CanvasStyle]][];
  const layouts = $derived<[LayoutKind, string][]>([['organic', t('Organic')], ['hierarchical', t('Hierarchical (top-down)')], ['grid', t('Grid')]]);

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

  // Colour palette preview (temporary, View menu): try several palettes, remembered in this browser.
  const PALETTES = [['ocean', 'Ocean', '#2563eb'], ['plum', 'Plum', '#7c3aed'], ['coral', 'Coral', '#e0533a'], ['citrus', 'Citrus', '#4f46e5'], ['mint', 'Mint', '#0d9488']] as const;
  let palette = $state((() => { try { return localStorage.getItem('conceptmappr:palette') ?? 'ocean'; } catch { return 'ocean'; } })());
  $effect(() => {
    document.documentElement.dataset.palette = palette;
    try { localStorage.setItem('conceptmappr:palette', palette); } catch { /* ignore */ }
  });

  // Opened with a shared map (#map=…): read it, clear the address, offer it once a profile is open.
  // Also when a link is opened in a tab where the app is already running (only the #… part changes).
  async function readSharedLink() {
    const code = sharedCodeInUrl();
    if (!code) return;
    history.replaceState(null, '', location.pathname + location.search);
    try {
      app.pendingShare = await decodeShared(code);
    } catch {
      app.notify(t('This link does not contain a readable map. Ask the sender to copy the whole link again.'), true);
    }
  }
  onMount(readSharedLink);
  $effect(() => {
    if (app.pendingShare && app.user && !app.loading) untrack(() => (app.dialog = 'add'));
  });

  // Map files dragged onto the app open the "Add maps" dialog.
  let fileDrag = $state(false);
  const hasFiles = (e: DragEvent) => !!e.dataTransfer?.types.includes('Files');
  function ondragover(e: DragEvent) {
    if (!app.user || app.loading || !hasFiles(e)) return;
    e.preventDefault();
    fileDrag = app.dialog !== 'add';
  }
  function ondrop(e: DragEvent) {
    fileDrag = false;
    if (!app.user || !hasFiles(e)) return;
    e.preventDefault();
    app.pendingFiles = Array.from(e.dataTransfer!.files);
    app.dialog = 'add';
  }

  const backupAge = $derived(app.user?.lastBackup ? Math.floor((Date.now() - app.user.lastBackup) / DAY) : null);
  /** The reminder banner was postponed until (“Later”). */
  let laterUntil = $state(0);
  $effect(() => {
    if (app.user) laterUntil = snoozedUntil(app.user.id);
  });
  const backupDue = $derived(!!app.user && backupDue_(app.user, app.library, app.persisted));
  const showBackupBanner = $derived(!!app.user && !app.loading && backupDue_(app.user, app.library, app.persisted, Date.now(), laterUntil));
  const backupLabel = $derived(backupAge === null ? t('never') : backupAge === 0 ? t('today') : backupAge === 1 ? t('yesterday') : t('{n} days ago', { n: backupAge }));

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
    app.notify(t('Something went wrong: {msg}', { msg: err?.message || String(e.reason) }), true);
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
    else if (!mod && k === 'escape' && app.selectMode) app.selectMode = false;
    else if (!mod && k === 'enter') {
      const sel = [...app.selectedNodes, ...app.selectedEdges];
      if (sel.length === 1) { e.preventDefault(); app.editingId = sel[0].id; }
    }
  }
</script>

<svelte:window {onkeydown} {onbeforeunload} {onunhandledrejection} onhashchange={readSharedLink} {ondragover} {ondrop} ondragleave={(e) => { if (!e.relatedTarget) fileDrag = false; }} />

{#if !app.user}
  <Login />
{:else}
{#if app.loading}
  <div class="loading">{t('Loading…')}</div>
{/if}

<div class="app" class:no-sidebar={!app.sidebar} class:no-panel={!app.panelOpen} hidden={app.loading}>
  <header class="topbar">
    <button class="icon-btn" title={t('Show or hide the map library')} aria-label={t('Show or hide the map library')} aria-expanded={app.sidebar} onclick={toggleLibrary}>☰</button>
    <span class="brand" title="ConceptMappR"><Logo size={26} /></span>
    {#if app.meta}
      <input class="title-input" aria-label={t('Map title')} value={app.meta.title} oninput={(e) => app.setMeta({ title: e.currentTarget.value })} />
    {/if}
    {#if app.meta}
    <span
      class="save-state {app.saveState}"
      title={app.saveState === 'error' ? app.saveError : t('Maps are stored in this browser on this device only, not on a server.')}
    ><span class="save-text">{app.saveState === 'saving' ? t('Saving…') : app.saveState === 'error' ? t('Not saved') : t('Saved in this browser')}</span></span>
    {/if}
    <div class="toolbar">
      {#if app.meta && !app.replay}
      <button class="btn" title={t('Add concept (N)')} onclick={() => canvas && app.addNodeAt(canvas.center())}>+<span class="btn-text">{' ' + t('Concept')}</span></button>
      <button class="icon-btn" title={t('Undo (⌘/Ctrl Z)')} onclick={() => app.undo()}>↶</button>
      <button class="icon-btn" title={t('Redo (⇧⌘/Ctrl Z)')} onclick={() => app.redo()}>↷</button>
      {@const selCount = app.selectedNodes.length + app.selectedEdges.length}
      <button class="icon-btn delete-btn" title={t('Delete selection (Del)')} aria-label={t('Delete selection (Del)')} disabled={!selCount} onclick={() => app.deleteSelection()}><Icon name="trash" size={17} />{#if selCount}<span class="count">{selCount}</span>{/if}</button>
      <button class="icon-btn" class:active={app.selectMode} title={t('Select several: tap to add or remove, drag on empty space to draw a box')} aria-label={t('Select several')} aria-pressed={app.selectMode} onclick={() => (app.selectMode = !app.selectMode)}><Icon name="select" size={17} /></button>
      <div class="menu-wrap">
        <button class="btn menu-btn" title={t('Layout')} aria-label={t('Layout')} onclick={() => (menu = menu === 'layout' ? null : 'layout')}><span class="btn-icon"><Icon name="layout" size={17} /></span><span class="btn-label">{t('Layout')}</span> ▾</button>
        {#if menu === 'layout'}
          <div class="menu layout-menu" role="menu" tabindex="-1" onmouseleave={() => (menu = null)}>
            <button
              class="menu-check"
              role="menuitemradio"
              aria-checked={app.showingManualLayout}
              title={app.hasManualLayout ? t('Bring back your own arrangement') : t('Drag concepts to arrange them yourself')}
              onclick={() => { menu = null; if (!app.showingManualLayout) app.restoreManualLayout(); }}
            >
              <span class="check-mark">{app.showingManualLayout ? '✓' : ''}</span>
              <span><span class="menu-label">{t('Manual')}</span><span class="menu-hint">{t('Your own arrangement')}</span></span>
            </button>
            <span class="menu-group">{t('Automatic')}</span>
            {#each layouts as [kind, label] (kind)}
              <button class="menu-check" role="menuitemradio" aria-checked={app.layoutMode === kind} onclick={() => { menu = null; app.autoLayout(kind); }}>
                <span class="check-mark">{app.layoutMode === kind ? '✓' : ''}</span><span>{label}</span>
              </button>
            {/each}
            {#if !app.showingManualLayout}
              <hr />
              <button title={t('Use this arrangement as your manual layout, e.g. after adjusting an automatic one')} onclick={() => { menu = null; app.keepAsManualLayout(); }}>
                <span class="menu-label">{t('Keep as manual layout')}</span>
              </button>
            {/if}
          </div>
        {/if}
      </div>
      {/if}
      <div class="menu-wrap">
        <button class="btn menu-btn" title={t('View')} aria-label={t('View')} onclick={() => (menu = menu === 'view' ? null : 'view')}><span class="btn-icon"><Icon name="view" size={17} /></span><span class="btn-label">{t('View')}</span> ▾</button>
        {#if menu === 'view'}
          <div class="menu" role="menu" tabindex="-1" onmouseleave={() => (menu = null)}>
            <span class="menu-group">{t('Canvas')}</span>
            {#each styles as [key, s] (key)}
              <button class="menu-check" role="menuitemradio" aria-checked={app.canvasStyle === key} onclick={() => { menu = null; app.setCanvasStyle(key); }}>
                <span class="check-mark">{app.canvasStyle === key ? '✓' : ''}</span>
                <span><span class="menu-label">{t(s.label)}</span><span class="menu-hint">{t(s.hint)}</span></span>
              </button>
            {/each}
            <hr />
            <span class="menu-group">{t('App colors (preview)')}</span>
            <div class="palette-row" role="radiogroup" aria-label={t('App colors (preview)')}>
              {#each PALETTES as [key, label, color] (key)}
                <button class="palette-sw" class:active={palette === key} role="radio" aria-checked={palette === key} title={t(label)} aria-label={t(label)} onclick={() => (palette = key)} style:background={color}></button>
              {/each}
            </div>
          </div>
        {/if}
      </div>
      {#if app.meta && !app.replay}
      <div class="menu-wrap">
        <button class="btn menu-btn" title={t('Export')} aria-label={t('Export')} onclick={() => (menu = menu === 'export' ? null : 'export')}><span class="btn-icon"><Icon name="export" size={17} /></span><span class="btn-label">{t('Export')}</span> ▾</button>
        {#if menu === 'export'}
          <div class="menu right export-menu" role="menu" tabindex="-1" onmouseleave={() => (menu = null)}>
            {#snippet item(icon: Parameters<typeof Icon>[1]['name'], label: string, hint: string, run: () => void)}
              <button class="menu-item" role="menuitem" title={hint} onclick={() => { menu = null; run(); }}><Icon name={icon} /><span>{label}</span></button>
            {/snippet}
            <span class="menu-group">{t('Share')}</span>
            {@render item('send', t('Send map…'), t('As a link, e.g. to your teacher'), () => (app.dialog = 'send'))}
            <span class="menu-group">{t('Picture')}</span>
            {@render item('image', t('Image (PNG)'), t('For documents and presentations'), () => app.exportAs('png'))}
            {@render item('vector', t('Vector image (SVG)'), t('Sharp at any size, editable in drawing programs'), () => app.exportAs('svg'))}
            <span class="menu-group">{t('Data')}</span>
            {@render item('chart', t('Analysis (Excel)'), t('Measures, concepts, links, comparison and aggregation in one file'), () => app.exportAs('xlsx'))}
            {@render item('table', t('Edge list (Excel)'), t('Concept, linking phrase, concept: one link per row'), () => app.exportAs('xlsx-edges'))}
            {@render item('file', t('Edge list (CSV)'), t('Concept, linking phrase, concept: one link per row'), () => app.exportAs('csv'))}
            {@render item('braces', t('ConceptMappR map (JSON)'), t('Open again with + New map → From files or links…'), () => app.exportAs('json'))}
            {@render item('network', 'CmapTools (CXL)', t('For CmapTools'), () => app.exportAs('cxl'))}
            <hr />
            <button class="menu-item" role="menuitem" title={t('The profile backup is in the profile menu')} onclick={() => { menu = 'user'; }}><Icon name="archive" /><span>{t('Back up all maps…')}</span></button>
          </div>
        {/if}
      </div>
      {/if}
    </div>
    <div class="menu-wrap">
      <button class="user-chip" class:due={backupDue} title={backupDue ? t('{name}: time for a backup', { name: app.user.name }) : app.user.name} onclick={() => (menu = menu === 'user' ? null : 'user')}>
        <span class="avatar small" style:background={app.user.color}>{app.user.name.split(/\s+/).slice(0, 2).map((w) => w[0]?.toUpperCase()).join('')}</span>
        <span class="user-name">{app.user.name}</span>
      </button>
      {#if menu === 'user'}
        <div class="menu right" role="menu" tabindex="-1" onmouseleave={() => (menu = null)}>
          <div class="menu-info">
            <strong>{t('Stored in this browser only')}</strong>
            {t('Your maps are not on a server. Clearing browser data deletes them. A backup keeps them safe and moves them to another browser.')}
            <span class="menu-keep">{app.persisted ? t('This browser has promised to keep them until you delete them.') : t('The browser may delete them when space runs low or after a long time without visits.')}</span>
            <span class="menu-backup" class:due={backupDue}>{t('Last backup: {when}', { when: backupLabel })}</span>
          </div>
          <button onclick={() => { menu = null; app.backupProfile(); }}>
            <span class="menu-label">{t('Back up profile')}</span><span class="menu-hint">{tn(app.library.length, 'The map and its versions in one file. Restore it on the profile screen.', 'All {n} maps and their versions in one file. Restore it on the profile screen.')}</span>
          </button>
          <hr />
          <span class="menu-group">{t('Language')}</span>
          {#each LANGS as [code, name] (code)}
            <button class="menu-check" role="menuitemradio" aria-checked={lang() === code} onclick={() => { menu = null; setLang(code); }}>
              <span class="check-mark">{lang() === code ? '✓' : ''}</span><span>{name}</span>
            </button>
          {/each}
          <hr />
          <button onclick={() => { menu = null; app.logout(); }}>{t('Switch profile')}</button>
        </div>
      {/if}
    </div>
    <button class="icon-btn panel-toggle" class:active={app.panelOpen} title={t('Show or hide the side panel')} aria-label={t('Show or hide the side panel')} aria-expanded={app.panelOpen} onclick={togglePanel}><Icon name="panel" size={18} /></button>
  </header>

  {#if app.sidebar}<Library />{/if}

  <SvelteFlowProvider>
    <Canvas bind:this={canvas} />
  </SvelteFlowProvider>

  <aside class="sidepanel" hidden={!app.panelOpen}>
    <div class="tabs-row">
      <nav class="tabs">
        {#each tabs as [key, label] (key)}
          <button class:active={app.panel === key} onclick={() => (app.panel = key)}>{label}</button>
        {/each}
      </nav>
      <button class="icon-btn panel-close" title={t('Close')} aria-label={t('Close')} onclick={() => (app.panelOpen = false)}>×</button>
    </div>
    {#if !app.meta}<p class="panel-empty">{t('Open or create a map to see its properties, analysis and comparison.')}</p>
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
    <span><strong>{t('Your latest changes are not saved.')}</strong> {app.saveError}</span>
    <button class="btn small" onclick={() => app.flush()}>{t('Retry')}</button>
    <button class="btn small" onclick={() => app.exportAs('json')} title={t('Keep a copy of this map as a file')}>{t('Download map')}</button>
  </div>
{/if}

{#if showBackupBanner && app.saveState !== 'error'}
  <div class="save-banner backup-banner" role="status">
    <span><strong>{t('Time for a backup.')}</strong> {t('Your maps are stored only in this browser. Last backup: {when}.', { when: backupLabel })}</span>
    <button class="btn small primary" onclick={() => app.backupProfile()}>{t('Back up now')}</button>
    <button class="btn small" title={t('Remind me again in 3 days')} onclick={() => (laterUntil = snooze(app.user!.id))}>{t('Later')}</button>
  </div>
{/if}

{#if app.user && app.dialog === 'send' && app.current}<SendDialog onclose={() => (app.dialog = null)} />{/if}
{#if app.user && app.dialog === 'add'}<AddMapsDialog onclose={() => (app.dialog = null)} />{/if}
{#if fileDrag}<div class="drop-overlay"><div>{t('Drop map files to add them')}</div></div>{/if}
{#if app.user && app.dialog === 'aggregate'}<AggregateDialog onclose={() => (app.dialog = null)} />{/if}

{#if app.toast}<div class="toast" class:error={app.toast.error} role={app.toast.error ? 'alert' : 'status'}>{app.toast.msg}</div>{/if}
