<!-- A suggested link (from Compare or the assistant) to accept or dismiss. -->
<script lang="ts">
  import { BaseEdge, EdgeLabel, useInternalNode, type EdgeProps } from '@xyflow/svelte';
  import { app, type GhostEdge } from './state.svelte';
  import { arrow, floatingPath } from './geometry';

  let { id, source, target, data, selected }: EdgeProps<GhostEdge> = $props();
  const color = $derived(selected ? '#4f46e5' : '#9aa0b4');

  const from = useInternalNode(() => ({ id: source }));
  const to = useInternalNode(() => ({ id: target }));
  const geo = $derived(from.current && to.current ? floatingPath(from.current, to.current, false) : null);
  import { t } from './i18n.svelte';
</script>

{#if geo && data}
  <BaseEdge {id} path={geo.path} style="stroke:{color};stroke-width:{selected ? 2 : 1.5};stroke-dasharray:6 5" />
  {#if data.direction !== 'none'}
    <polygon class="arrow" points={arrow(geo.end, 1.5)} fill={color} />
  {/if}
  {#if data.direction === 'both'}
    <polygon class="arrow" points={arrow(geo.start, 1.5)} fill={color} />
  {/if}
  <EdgeLabel x={geo.label.x} y={geo.label.y} transparent>
    <div class={['link-label', 'ghost-label', `origin-${data.origin}`, 'nodrag', 'nopan', { selected }]} title={data.rationale}>
      {data.label || '(link)'}
      <span class="ghost-actions inline">
        <button title={t('Add to my map')} onclick={() => app.acceptGhost(id)}>✓</button>
        <button title={t('Dismiss')} onclick={() => app.rejectGhost(id)}>✕</button>
      </span>
    </div>
  </EdgeLabel>
{/if}
