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
</script>

<div
  class={['canvas', { replaying: !!app.replay }]}
  data-style={app.canvasStyle}
  style:--canvas={look.ground}
  bind:this={wrapper}
  role="application"
  ondblclick={(e) => {
    if ((e.target as HTMLElement).classList.contains('svelte-flow__pane')) {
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
    connectionRadius={30}
    zoomOnDoubleClick={false}
    deleteKey={['Backspace', 'Delete']}
    multiSelectionKey={['Meta', 'Control', 'Shift']}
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
      <h2>No maps yet</h2>
      <p>Create a new concept map, or import one (CSV, TSV, TXT, CXL or JSON).</p>
      <div class="row">
        <button class="btn primary" onclick={() => app.newMap()}>+ New map</button>
        <button class="btn" onclick={() => importInput?.click()}>Import…</button>
      </div>
      <input
        bind:this={importInput}
        type="file"
        multiple
        hidden
        accept=".csv,.tsv,.txt,.cxl,.json"
        onchange={(e) => { const f = e.currentTarget.files; if (f?.length) app.importFiles(Array.from(f)); e.currentTarget.value = ''; }}
      />
    </div>
  {:else if app.concepts.length === 0 && !app.replay}
    <div class="empty-hint"><p><b>Double-click</b> anywhere to add your first concept,<br />or import a file from the sidebar.</p></div>
  {/if}
  {#if app.replay}
    {@const r = app.replay}
    {@const { seg, n } = app.replaySegment(r.t)}
    {@const c = r.counts[seg]}
    <div class="replay-bar">
      <div class="replay-head">
        <strong>
          {#if n > 1}<span class="muted">Step {seg + 1} of {n} ·</span>{' '}{/if}{app.stepLabel(r.keys[seg])} → {app.stepLabel(r.keys[seg + 1])}
        </strong>
        <span class="replay-legend">
          <span class="lg added">+{c.added} new</span>
          <span class="lg removed">−{c.removed} removed</span>
          <span class="lg changed">{c.changed} edited</span>
          <span class="lg">{c.moved} moved</span>
          <span class="lg">{c.links} link change{c.links === 1 ? '' : 's'}</span>
        </span>
      </div>
      <div class="replay-controls">
        <div class="replay-buttons">
          <button class="btn small icon" title="Previous step (←)" aria-label="Previous step" disabled={r.t <= 0} onclick={() => app.stepReplay(-1)}>⏮</button>
          <button class="btn small play" onclick={() => (r.playing ? app.pauseReplay() : app.playReplay())}>{r.playing ? 'Pause' : r.t >= 1 ? 'Replay' : 'Play'}</button>
          <button class="btn small icon" title="Next step (→)" aria-label="Next step" disabled={r.t >= 1} onclick={() => app.stepReplay(1)}>⏭</button>
        </div>
        <div class="replay-track">
          <input
            type="range"
            min="0"
            max="1"
            step="0.001"
            value={r.t}
            aria-label="Position in the replay"
            oninput={(e) => { app.pauseReplay(); app.setReplayT(+e.currentTarget.value); }}
          />
          <div class="replay-ticks">
            {#each r.keys as k, i (k)}
              <button
                class="tick"
                class:passed={r.t * n >= i - 0.001}
                style:left="{(i / n) * 100}%"
                title="Jump to {app.stepLabel(k)}"
                onclick={() => { app.pauseReplay(); app.setReplayT(i / n); }}
              >{app.stepLabel(k, true)}</button>
            {/each}
          </div>
        </div>
        <div class="menu-wrap">
          <button class="btn small" onclick={() => (stepsOpen = !stepsOpen)} aria-expanded={stepsOpen}>Steps ({r.keys.length}) ▾</button>
          {#if stepsOpen}
            <div class="menu right steps-menu" role="menu" tabindex="-1" onmouseleave={() => (stepsOpen = false)}>
              <p class="menu-hint">Animate through these steps, oldest first.</p>
              {#each [...app.versions].reverse() as v (v.at)}
                <label class="check">
                  <input
                    type="checkbox"
                    checked={r.keys.includes(v.at)}
                    onchange={(e) => app.startReplay(e.currentTarget.checked ? [...r.keys, v.at] : r.keys.filter((k) => k !== v.at))}
                  />
                  <span>{app.stepLabel(v.at)}{" "}<small class="muted">· {v.name}</small></span>
                </label>
              {/each}
              <label class="check">
                <input
                  type="checkbox"
                  checked={r.keys.includes('now')}
                  onchange={(e) => app.startReplay(e.currentTarget.checked ? [...r.keys, 'now'] : r.keys.filter((k) => k !== 'now'))}
                />
                <span>Now <small class="muted">· the current map</small></span>
              </label>
            </div>
          {/if}
        </div>
        <button class="btn small primary" onclick={() => app.endReplay()}>Done</button>
      </div>
    </div>
  {/if}
  {#if app.ghostCount > 0}
    <div class="ghost-bar">
      {app.ghostCount} suggestion{app.ghostCount > 1 ? 's' : ''} on the map — accept with ✓, dismiss with ✕
      <button class="btn small" onclick={() => app.clearGhosts()}>Dismiss all</button>
    </div>
  {/if}
</div>
