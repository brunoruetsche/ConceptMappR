<script lang="ts">
  import { BaseEdge, EdgeLabel, useInternalNode, type EdgeProps } from '@xyflow/svelte';
  import { DEFAULT_LINK, type LinkEdge } from './model';
  import { app } from './state.svelte';
  import { arrow, floatingPath } from './geometry';
  import InlineEditor from './InlineEditor.svelte';

  let { id, source, target, data, selected }: EdgeProps<LinkEdge> = $props();

  const from = useInternalNode(() => ({ id: source }));
  const to = useInternalNode(() => ({ id: target }));
  const reversed = $derived(app.edges.some((e) => e.source === target && e.target === source && e.id !== id));
  const geo = $derived(from.current && to.current ? floatingPath(from.current, to.current, reversed) : null);

  // The canvas style may override the default link colour (--link-override) and the selection
  // colour (--link-selected); a colour the user chose is kept; analysis overlays win.
  const color = $derived(
    app.edgeOverlay[id]?.color ?? (selected ? 'var(--link-selected, #1b1f3b)' : data!.color === DEFAULT_LINK.color ? `var(--link-override, ${data!.color})` : data!.color),
  );
  const width = $derived(data!.width + (selected ? 1 : 0));
  const editing = $derived(app.editingId === id);
  const proposal = $derived(app.relabels[id]);
  const fade = $derived(app.replayFade[id]);
  const replayColor = $derived(fade?.kind === 'added' ? '#16a34a' : fade?.kind === 'removed' ? '#e11d48' : fade?.kind === 'changed' ? '#d97706' : null);
  import { t } from './i18n.svelte';
</script>

{#if geo && data}
  {@const c = replayColor ?? color}
  {@const op = fade ? `;opacity:${fade.alpha}` : ''}
  <BaseEdge {id} path={geo.path} interactionWidth={18} style="stroke:{c};stroke-width:{width}{op}" />
  {#if data.direction !== 'none'}
    <polygon class="arrow" points={arrow(geo.end, data.width)} style="fill: {c}{op}" />
  {/if}
  {#if data.direction === 'both'}
    <polygon class="arrow" points={arrow(geo.start, data.width)} style="fill: {c}{op}" />
  {/if}

  {#if data.label || editing || (selected && !app.replay) || proposal}
    <EdgeLabel x={geo.label.x} y={geo.label.y} transparent>
      <div
        class={['link-label', 'nodrag', 'nopan', { selected, empty: !data.label }]}
        style:font-size="{data.fontSize}px"
        style:border-color={replayColor ?? app.edgeOverlay[id]?.color}
        style:opacity={fade?.alpha}
        title={typeof data.count === 'number' ? `${t('In {k} of {n} maps', { k: data.count, n: data.total as number })}: ${app.sourcesOf(data.sources).map((s) => s.name).join(', ')}` : undefined}
        role="button"
        tabindex="-1"
        ondblclick={(e) => { e.stopPropagation(); app.editingId = id; }}
      >
        {#if editing}
          <InlineEditor
            value={data.label}
            placeholder={t('linking phrase')}
            style="font-size:{data.fontSize}px"
            ondone={(v) => {
              if (v !== null) app.updateEdges([id], { label: v.trim() });
              app.editingId = null;
            }}
          />
        {:else}
          {data.label || t('add linking phrase')}
        {/if}
      </div>
      {#if proposal}
        <div class="relabel-chip edge nodrag nopan" title={proposal.rationale}>
          <span class="relabel-hint">{t('Suggested:')}</span> <b>{proposal.label}</b>
          <span class="ghost-actions inline">
            <button title={t('Use this text')} onclick={(e) => { e.stopPropagation(); app.acceptRelabel(id); }}>✓</button>
            <button title={t('Keep my text')} onclick={(e) => { e.stopPropagation(); app.rejectRelabel(id); }}>✕</button>
          </span>
        </div>
      {/if}
    </EdgeLabel>
  {/if}
{/if}
