<script lang="ts">
  import { Handle, NodeResizer, Position, type NodeProps } from '@xyflow/svelte';
  import { DEFAULT_NODE, scaleColor, type ConceptNode } from './model';
  import { app } from './state.svelte';
  import InlineEditor from './InlineEditor.svelte';
  import Icon from './ui/Icon.svelte';

  let { id, data, selected, width }: NodeProps<ConceptNode> = $props();

  const editing = $derived(app.editingId === id);
  const overlay = $derived(app.nodeOverlay[id]);
  const fade = $derived(app.replayFade[id]);
  /** Aggregated maps: how many maps contain the concept, as a colored number like in Analyze. */
  const aggColor = $derived(
    typeof data.count === 'number' && data.total ? scaleColor(typeof data.scale === 'number' ? data.scale : (data.count as number) / (data.total as number)) : null,
  );
  /** The aggregated map hides how often concepts occur: no badge, the tooltip moves to the concept. */
  const hideCounts = $derived(!!app.meta?.aggregate?.hideCounts);
  const aggTitle = $derived(
    typeof data.count === 'number'
      ? `${t('In {k} of {n} maps', { k: data.count, n: data.total as number })}: ${app.sourcesOf(data.sources).map((s) => s.name).join(', ')}` +
          (Array.isArray(data.variants) ? `\n${t('Also written as: {labels}', { labels: data.variants.join(', ') })}` : '')
      : undefined,
  );
  const proposal = $derived(app.relabels[id]);
  const polygon = $derived(data.shape === 'diamond' || data.shape === 'hexagon');
  const imageOnly = $derived(!!data.image && data.imageMode !== 'caption');
  const points = $derived(data.shape === 'diamond' ? '50,1 99,50 50,99 1,50' : '14,1 86,1 99,50 86,99 14,99 1,50');
  const sides = [Position.Top, Position.Right, Position.Bottom, Position.Left];
  import { t } from './i18n.svelte';
  /** Comparison marks, drawn so they sit exactly in the middle of the badge. */
  const MARKS: Record<string, 'check' | 'approx' | 'unequal'> = { '✓': 'check', '≈': 'approx', '≠': 'unequal' };
</script>

<div
  class={['concept', `shape-${data.shape}`, fade && `replay-${fade.kind}`, { 'own-fill': data.fill !== DEFAULT_NODE.fill, 'own-stroke': data.stroke !== DEFAULT_NODE.stroke, 'own-text': data.textColor !== DEFAULT_NODE.textColor, sized: !!width, 'image-only': imageOnly, 'has-image': !!data.image, selected }]}
  style:opacity={fade?.alpha}
  style:--fill={data.fill}
  style:--fill-base={data.fill}
  style:--stroke={data.stroke}
  style:--text={data.textColor}
  style:font-size="{data.fontSize}px"
  title={overlay?.title ?? (hideCounts ? aggTitle : undefined)}
  role="button"
  tabindex="-1"
  ondblclick={(e) => { e.stopPropagation(); app.editingId = id; }}
>
  <NodeResizer isVisible={selected && !app.selectMode && app.selectedNodes.length === 1} minWidth={60} minHeight={36} color="#4c6ef5" />

  {#if polygon && !imageOnly}
    <svg class="shape-bg" viewBox="0 0 100 100" preserveAspectRatio="none">
      <polygon {points} style="fill: var(--fill); stroke: var(--stroke)" stroke-width={selected ? 2.5 : 1.5} vector-effect="non-scaling-stroke" />
    </svg>
  {/if}

  {#if data.image}
    <img class="concept-img" src={data.image} alt={data.label} draggable="false" />
  {/if}

  {#if !imageOnly || editing}
    <div class="concept-label">
      {#if editing}
        <InlineEditor
          multiline
          value={data.label}
          placeholder={t('Concept')}
          style="font-size:{data.fontSize}px;color:var(--text)"
          ondone={(v) => {
            if (v !== null) app.updateNodes([id], { label: v.trim() });
            app.editingId = null;
          }}
        />
      {:else if data.label}
        {data.label}
      {:else if !data.image}
        <span class="placeholder">{t('Double-click to name')}</span>
      {/if}
    </div>
  {/if}

  {#if overlay?.badge}<span class="badge" style:background={overlay.badgeColor} style:color={overlay.badgeText}>{#if MARKS[overlay.badge]}<Icon name={MARKS[overlay.badge]} size={15} weight={3} />{:else}{overlay.badge}{/if}</span>
  {:else if typeof data.count === 'number' && !hideCounts}<span class="badge" style:background={aggColor?.background} style:color={aggColor?.text} title={`${aggTitle}\n${t('Larger and darker: found in more maps.')}`}>{data.count}/{data.total}</span>{/if}

  {#if proposal}
    <div class="relabel-chip nodrag" title={proposal.rationale}>
      <span class="relabel-hint">{t('Suggested:')}</span> <b>{proposal.label}</b>
      <span class="ghost-actions inline">
        <button title={t('Use this text')} onclick={(e) => { e.stopPropagation(); app.acceptRelabel(id); }}>✓</button>
        <button title={t('Keep my text')} onclick={(e) => { e.stopPropagation(); app.rejectRelabel(id); }}>✕</button>
      </span>
    </div>
  {/if}

  {#each sides as side (side)}
    <Handle id={side} type="source" position={side} class="handle" />
  {/each}
</div>
