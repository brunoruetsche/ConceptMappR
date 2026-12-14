<script lang="ts">
  import {
    Background,
    BackgroundVariant,
    ConnectionMode,
    Controls,
    MiniMap,
    SvelteFlow,
    useSvelteFlow,
    type OnConnectEnd,
  } from '@xyflow/svelte';
  import '@xyflow/svelte/dist/style.css';
  import { app } from './state.svelte';
  import { CANVAS_STYLES, type ConceptData } from './model';
  import ConceptNode from './ConceptNode.svelte';
  import GhostNode from './GhostNode.svelte';
  import LinkEdge from './LinkEdge.svelte';
  import GhostEdge from './GhostEdge.svelte';

  const flow = useSvelteFlow();
  app.flow = flow;

  const nodeTypes = { concept: ConceptNode, ghost: GhostNode };
  const edgeTypes = { link: LinkEdge, ghostLink: GhostEdge };
  let wrapper: HTMLDivElement;
  let importInput = $state<HTMLInputElement>();
  let stepsOpen = $state(false);
  const look = $derived(CANVAS_STYLES[app.canvasStyle]);
  // Fingers are less precise than a mouse: snap to a handle from further away.
  const coarse = typeof matchMedia !== 'undefined' && matchMedia('(pointer: coarse)').matches;

  export function center() {
    const r = wrapper.getBoundingClientRect();
    return flow.screenToFlowPosition({ x: r.left + r.width / 2, y: r.top + r.height / 2 });
  }

  // Dropping a new link on a concept body connects it; on empty space it
  // creates a new linked concept.
  const onconnectend: OnConnectEnd = (event, state) => {
    if (state.isValid || !state.fromNode) return;
    const pt = 'changedTouches' in event ? event.changedTouches[0] : event;
    const el = document.elementFromPoint(pt.clientX, pt.clientY)?.closest('.svelte-flow__node');
    const targetId = el?.getAttribute('data-id');
    if (targetId) {
      app.connect(state.fromNode.id, targetId);
      return;
    }
    app.addLinkedNode(state.fromNode.id, flow.screenToFlowPosition({ x: pt.clientX, y: pt.clientY }));
  };
  // Select mode: a tap on a concept or link adds it to the selection or removes it,
  // instead of selecting only it (also on a handle, which covers much of a concept on touch screens).
  const selecting = $derived(app.selectMode && !app.replay);
  function onclickcapture(e: MouseEvent) {
    if (!selecting) return;
    // A click right after a two-finger gesture is part of it, not a tap.
    if (performance.now() - pinchEnded < 400) return e.stopPropagation();
    const target = e.target as HTMLElement;
    if (target.closest('button, input, textarea, [contenteditable="true"], .link-label, .svelte-flow__controls, .svelte-flow__minimap')) return;
    const id = target.closest('.svelte-flow__node-concept, .svelte-flow__edge')?.getAttribute('data-id');
    if (id && (target.closest('.svelte-flow__node') || app.links.some((l) => l.id === id))) {
      e.stopPropagation();
      app.toggleSelected(id);
    }
  }
  // The canvas clears the selection on a tap on empty space and when a box starts;
  // in select mode it is kept, so a box adds to it.
  let kept: string[] | null = null;
  function onpointerdowncapture(e: PointerEvent) {
    if (e.isPrimary) {
      kept = selecting && (e.target as HTMLElement).classList.contains('svelte-flow__pane')
        ? [...app.nodes, ...app.edges].filter((x) => x.selected).map((x) => x.id)
        : null;
    }
    trackTouch(e);
  }
  // In select mode one finger draws a box, so the canvas does not move the map on touch
  // at all; two fingers move and zoom it here instead (and the box is not extended).
  const touches = new Map<number, { x: number; y: number }>();
  let pinch: { dist: number; cx: number; cy: number; vp: { x: number; y: number; zoom: number } } | null = null;
  let pinched = false; // until all fingers are lifted
  let pinchEnded = 0;
  // The selection when the first finger touched: the canvas may clear it during the gesture
  // (the first finger starts a box), so it is set again when the gesture ends.
  let gestureSelection: string[] = [];
  function spread() {
    const r = wrapper.getBoundingClientRect();
    const [a, b] = [...touches.values()];
    return { dist: Math.hypot(a.x - b.x, a.y - b.y) || 1, cx: (a.x + b.x) / 2 - r.left, cy: (a.y + b.y) / 2 - r.top };
  }
  function trackTouch(e: PointerEvent) {
    if (!selecting || e.pointerType !== 'touch') return;
    if (touches.size === 0) gestureSelection = [...app.nodes, ...app.edges].filter((x) => x.selected).map((x) => x.id);
    touches.set(e.pointerId, { x: e.clientX, y: e.clientY });
    if (touches.size === 2) {
      pinch = { ...spread(), vp: flow.getViewport() };
      pinched = true;
    }
  }
  function onpointermovecapture(e: PointerEvent) {
    if (!touches.has(e.pointerId)) return;
    touches.set(e.pointerId, { x: e.clientX, y: e.clientY });
    if (!pinched) return;
    e.stopPropagation();
    if (!pinch || touches.size < 2) return;
    const now = spread();
    const zoom = Math.min(3, Math.max(0.1, pinch.vp.zoom * (now.dist / pinch.dist)));
    const k = zoom / pinch.vp.zoom;
    // The point between the fingers stays under them while they move apart or together.
    flow.setViewport({ zoom, x: now.cx - (pinch.cx - pinch.vp.x) * k, y: now.cy - (pinch.cy - pinch.vp.y) * k });
  }
  function onpointerupcapture(e: PointerEvent) {
    if (!touches.delete(e.pointerId)) return;
    if (touches.size < 2) pinch = null;
    if (touches.size === 0 && pinched) {
      pinched = false;
      pinchEnded = performance.now();
      restoreAfterUp = gestureSelection;
    }
  }
  // After the canvas has handled the lifted finger (this listener is on the window, so it
  // runs after the canvas's own): set the selection from before the gesture again.
  let restoreAfterUp: string[] | null = null;
  function onwindowpointerup() {
    const ids = restoreAfterUp;
    restoreAfterUp = null;
    if (ids) afterCanvas(() => app.setSelection(ids));
  }
  // Two fingers do not drag a concept that one of them is on.
  function ontouchmovecapture(e: TouchEvent) {
    if (pinched) e.stopPropagation();
  }
  function restoreKept() {
    const ids = kept;
    kept = null;
    if (ids?.length) afterCanvas(() => app.addToSelection(ids));
  }
  // Runs after the canvas has applied its own selection changes (it does so in a microtask),
  // but before the screen is drawn again, so a cleared selection does not flicker; once more
  // a bit later in case a phone sends further events.
  function afterCanvas(fn: () => void) {
    queueMicrotask(() => queueMicrotask(fn));
    setTimeout(fn, 60);
  }
  import { t, tn } from './i18n.svelte';
</script>

<svelte:window onpointerup={onwindowpointerup} onpointercancel={onwindowpointerup} />

<div
  class={['canvas', { replaying: !!app.replay, selecting }]}
  data-style={app.canvasStyle}
  style:--canvas={look.ground}
  bind:this={wrapper}
  role="application"
  {onclickcapture}
  {onpointerdowncapture}
  {onpointermovecapture}
  {onpointerupcapture}
  onpointercancelcapture={onpointerupcapture}
  {ontouchmovecapture}
  ondblclick={(e) => {
    if (!selecting && (e.target as HTMLElement).classList.contains('svelte-flow__pane')) {
      app.addNodeAt(flow.screenToFlowPosition({ x: e.clientX, y: e.clientY }));
    }
  }}
>
  <SvelteFlow
    bind:nodes={app.nodes}
    bind:edges={app.edges}
    {nodeTypes}
    {edgeTypes}
    connectionMode={ConnectionMode.Loose}
    connectionRadius={coarse ? 50 : 30}
    zoomOnDoubleClick={false}
    deleteKey={['Backspace', 'Delete']}
    multiSelectionKey={['Meta', 'Control', 'Shift']}
    selectionOnDrag={selecting}
    panOnDrag={!selecting}
    selectNodesOnDrag={!selecting}
    paneDragThreshold={selecting && coarse ? 20 : 1}
    onpaneclick={restoreKept}
    onselectionend={restoreKept}
    minZoom={0.1}
    maxZoom={3}
    snapGrid={[10, 10]}
    forceColorMode="light"
    proOptions={{ hideAttribution: true }}
    onbeforeconnect={(c) => app.newLink(c.source, c.target)}
    {onconnectend}
  >
    {#key app.canvasStyle}
      <Background
        variant={look.lines ? BackgroundVariant.Lines : BackgroundVariant.Dots}
        gap={look.lines ? 24 : 20}
        size={look.lines ? 1 : 1.2}
        bgColor={look.ground}
        patternColor={look.pattern}
      />
    {/key}
    <Controls showLock={false} position="bottom-left" />
    <MiniMap
      pannable
      zoomable
      position="bottom-right"
      nodeColor={(n) => (n.type === 'ghost' ? '#e2e8f0' : (n.data as ConceptData).fill === '#ffffff' ? '#cbd5e1' : (n.data as ConceptData).fill)}
      nodeStrokeColor={(n) => (n.type === 'ghost' ? '#cbd5e1' : (n.data as ConceptData).stroke)}
      nodeBorderRadius={6}
    />
  </SvelteFlow>

  {#if !app.meta && !app.loading}
    <div class="empty-maps">
      <h2>{t('No maps yet')}</h2>
      <p>{t('Create a new concept map, or import one (Excel, CSV, TSV, TXT, CXL or JSON).')}</p>
      <div class="row">
        <button class="btn primary" onclick={() => app.newMap()}>+ {t('New map')}</button>
        <button class="btn" onclick={() => importInput?.click()}>{t('Import…')}</button>
      </div>
      <input
        bind:this={importInput}
        type="file"
        multiple
        hidden
        accept=".csv,.tsv,.txt,.xlsx,.cxl,.json"
        onchange={(e) => { const f = e.currentTarget.files; if (f?.length) app.importFiles(Array.from(f)); e.currentTarget.value = ''; }}
      />
    </div>
  {:else if app.concepts.length === 0 && !app.replay}
    <div class="empty-hint"><p>{@html coarse ? t('<b>Double-tap</b> anywhere to add your first concept,<br />or import a file from the library.') : t('<b>Double-click</b> anywhere to add your first concept,<br />or import a file from the sidebar.')}</p></div>
  {/if}
  {#if app.replay}
    {@const r = app.replay}
    {@const { seg, n } = app.replaySegment(r.t)}
    {@const c = r.counts[seg]}
    <div class="replay-bar">
      <div class="replay-head">
        <strong>
          {#if n > 1}<span class="muted">{t('Step {i} of {n}', { i: seg + 1, n })} ·</span>{' '}{/if}{app.stepLabel(r.keys[seg])} → {app.stepLabel(r.keys[seg + 1])}
        </strong>
        <span class="replay-legend">
          <span class="lg added">+{t('{n} new', { n: c.added })}</span>
          <span class="lg removed">−{t('{n} removed', { n: c.removed })}</span>
          <span class="lg changed">{t('{n} edited', { n: c.changed })}</span>
          <span class="lg">{t('{n} moved', { n: c.moved })}</span>
          <span class="lg">{tn(c.links, '{n} link change', '{n} link changes')}</span>
        </span>
      </div>
      <div class="replay-controls">
        <div class="replay-buttons">
          <button class="btn small icon" title={t('Previous step (←)')} aria-label={t('Previous step')} disabled={r.t <= 0} onclick={() => app.stepReplay(-1)}>⏮</button>
          <button class="btn small play" onclick={() => (r.playing ? app.pauseReplay() : app.playReplay())}>{r.playing ? t('Pause') : r.t >= 1 ? t('Replay') : t('Play')}</button>
          <button class="btn small icon" title={t('Next step (→)')} aria-label={t('Next step')} disabled={r.t >= 1} onclick={() => app.stepReplay(1)}>⏭</button>
        </div>
        <div class="replay-track">
          <input
            type="range"
            min="0"
            max="1"
            step="0.001"
            value={r.t}
            aria-label={t('Position in the replay')}
            oninput={(e) => { app.pauseReplay(); app.setReplayT(+e.currentTarget.value); }}
          />
          <div class="replay-ticks">
            {#each r.keys as k, i (k)}
              <button
                class="tick"
                class:passed={r.t * n >= i - 0.001}
                style:left="{(i / n) * 100}%"
                title={t('Jump to {step}', { step: app.stepLabel(k) })}
                onclick={() => { app.pauseReplay(); app.setReplayT(i / n); }}
              >{app.stepLabel(k, true)}</button>
            {/each}
          </div>
        </div>
        <div class="menu-wrap">
          <button class="btn small" onclick={() => (stepsOpen = !stepsOpen)} aria-expanded={stepsOpen}>{t('Steps')} ({r.keys.length}) ▾</button>
          {#if stepsOpen}
            <div class="menu right steps-menu" role="menu" tabindex="-1" onmouseleave={() => (stepsOpen = false)}>
              <p class="menu-hint">{t('Animate through these steps, oldest first.')}</p>
              {#each [...app.versions].reverse() as v (v.at)}
                <label class="check">
                  <input
                    type="checkbox"
                    checked={r.keys.includes(v.at)}
                    onchange={(e) => app.startReplay(e.currentTarget.checked ? [...r.keys, v.at] : r.keys.filter((k) => k !== v.at))}
                  />
                  <span>{app.stepLabel(v.at)}{" "}<small class="muted">· {app.versionLabel(v)}</small></span>
                </label>
              {/each}
              <label class="check">
                <input
                  type="checkbox"
                  checked={r.keys.includes('now')}
                  onchange={(e) => app.startReplay(e.currentTarget.checked ? [...r.keys, 'now'] : r.keys.filter((k) => k !== 'now'))}
                />
                <span>{t('Now')} <small class="muted">· {t('the current map')}</small></span>
              </label>
            </div>
          {/if}
        </div>
        <button class="btn small primary" onclick={() => app.endReplay()}>{t('Done')}</button>
      </div>
    </div>
  {/if}
  {#if app.ghostCount > 0}
    <div class="ghost-bar">
      {tn(app.ghostCount, '{n} suggestion on the map — accept with ✓, dismiss with ✕', '{n} suggestions on the map — accept with ✓, dismiss with ✕')}
      <button class="btn small" onclick={() => app.clearGhosts()}>{t('Dismiss all')}</button>
    </div>
  {/if}
</div>
