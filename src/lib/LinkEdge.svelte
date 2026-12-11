<script lang="ts">
  import { BaseEdge, EdgeLabel, useInternalNode, type EdgeProps } from '@xyflow/svelte';
  import { DEFAULT_LINK, scaleColor, type LinkEdge } from './model';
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
  /** Aggregated maps: all linking phrases with counts. */
  const phrases = $derived(Array.isArray(data?.phrases) ? (data.phrases as { label: string; count: number }[]) : []);
  /** Aggregation counts on links only where concepts show them too: not while Analyze or Compare mark the concepts. */
  const showCounts = $derived(app.panel !== 'analyze' && !app.comparison);
  /** The aggregated map hides how often links occur (the tooltip still tells). */
  const hideCounts = $derived(!!app.meta?.aggregate?.hideCounts);
  const allPhrases = $derived(!!app.meta?.aggregate?.allPhrases && phrases.length > 1 && showCounts);
  const phraseList = $derived(phrases.map((p) => `${p.label} (${p.count})`).join(', '));
  const MAX_LINES = 4;
  /** Color of a phrase count, on the same scale as the link counts (range of all links). */
  const phraseColor = (c: number) => {
    const [lo, hi] = Array.isArray(data?.range) ? (data.range as [number, number]) : [0, Number(data?.total ?? 1)];
    return scaleColor(hi > lo ? Math.min(1, Math.max(0, (c - lo) / (hi - lo))) : 0.5);
  };
  /** Aggregated maps: how many maps contain the link, as a colored number like on concepts. */
  const countColor = $derived(
    typeof data?.count === 'number' && data.total ? scaleColor(typeof data.scale === 'number' ? data.scale : (data.count as number) / (data.total as number)) : null,
  );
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
        class:many={allPhrases}
        title={typeof data.count === 'number'
          ? `${t('In {k} of {n} maps', { k: data.count, n: data.total as number })}: ${app.sourcesOf(data.sources).map((s) => s.name).join(', ')}` +
            (phrases.length > 1 ? `\n${t('Linking phrases: {list}', { list: phraseList })}` : '') +
            (hideCounts ? '' : `\n${t('Thicker and darker: found in more maps.')}`)
          : undefined}
        role="button"
        tabindex="-1"
        onclick={(e) => { if (!editing) { e.stopPropagation(); app.selectEdge(id, app.selectMode || e.shiftKey || e.metaKey || e.ctrlKey); } }}
        onkeydown={(e) => { if (e.key === 'Enter' && !editing) { e.preventDefault(); if (selected) app.editingId = id; else app.selectEdge(id); } }}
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
        {:else if allPhrases}
          {#each phrases.slice(0, MAX_LINES) as p (p.label)}
            <span class="phrase-line">{p.label}{#if !hideCounts}<small class="link-count" style:background={phraseColor(p.count).background} style:color={phraseColor(p.count).text}>{p.count}</small>{/if}</span>
          {/each}
          {#if phrases.length > MAX_LINES}<span class="phrase-more">{t('+{n} more', { n: phrases.length - MAX_LINES })}</span>{/if}
        {:else}
          {data.label || t('add linking phrase')}{#if typeof data.count === 'number' && showCounts && !hideCounts}<small class="link-count" style:background={countColor?.background} style:color={countColor?.text}>{data.count}</small>{/if}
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
