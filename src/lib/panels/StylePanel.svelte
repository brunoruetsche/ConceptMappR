<!-- Properties of the current selection, or of the map itself. -->
<script lang="ts">
  import { app } from '../state.svelte';
  import { LINK_COLORS, STROKES, THEMES, type ConceptData, type Direction, type LinkData, type Shape } from '../model';
  import Section from '../ui/Section.svelte';
  import Icon from '../ui/Icon.svelte';
  import Segmented from '../ui/Segmented.svelte';
  import Swatches from '../ui/Swatches.svelte';
  import { t, tn } from '../i18n.svelte';
  // Touch screens get help with taps and toolbar buttons instead of mouse and keyboard.
  const touch = typeof matchMedia !== 'undefined' && matchMedia('(pointer: coarse)').matches;

  const shapes: Shape[] = ['rounded', 'rectangle', 'ellipse', 'diamond', 'hexagon'];
  const SHAPE_NAMES: Record<Shape, string> = { rounded: 'Rounded', rectangle: 'Rectangle', ellipse: 'Ellipse', diamond: 'Diamond', hexagon: 'Hexagon' };
  let fileInput = $state<HTMLInputElement>();

  /** Value shared by all items, or undefined when they differ. */
  const common = <T, K extends keyof T>(items: T[], key: K): T[K] | undefined =>
    items.every((i) => i[key] === items[0][key]) ? items[0][key] : undefined;

  const nodeIds = $derived(app.selectedNodes.map((n) => n.id));
  const nd = $derived(app.selectedNodes.map((n) => n.data));
  const edgeIds = $derived(app.selectedEdges.map((e) => e.id));
  const ed = $derived(app.selectedEdges.map((e) => e.data!));
  const setNode = (patch: Partial<ConceptData>) => app.updateNodes(nodeIds, patch);
  const setEdge = (patch: Partial<LinkData>) => app.updateEdges(edgeIds, patch);
  const hasImage = $derived(nd.some((d) => d.image));
  const agg = $derived(app.meta?.aggregate);
</script>

{#snippet sources(d: Record<string, unknown>)}
  <div class="agg-in">
    <span class="hint">{t('In {k} of {n} maps', { k: d.count as number, n: d.total as number })}:</span>
    <span class="agg-in-list">
      {#each app.sourcesOf(d.sources) as s, i (i)}
        {#if s.id}
          <button class="chip small" title={t('Open this map')} onclick={() => app.open(s.id!)}>{s.name}</button>
        {:else}
          <span class="chip small static">{s.name}</span>
        {/if}
      {/each}
    </span>
  </div>
{/snippet}

{#snippet shapeIcon(shape: Shape)}
  <svg width="26" height="18" viewBox="0 0 26 18" fill="none" stroke="currentColor" stroke-width="1.6">
    {#if shape === 'rectangle'}<rect x="2" y="3" width="22" height="12" />
    {:else if shape === 'rounded'}<rect x="2" y="3" width="22" height="12" rx="4" />
    {:else if shape === 'ellipse'}<ellipse cx="13" cy="9" rx="11" ry="6.5" />
    {:else if shape === 'diamond'}<polygon points="13,1.5 24.5,9 13,16.5 1.5,9" />
    {:else}<polygon points="6,2 20,2 24.5,9 20,16 6,16 1.5,9" />{/if}
  </svg>
{/snippet}

<div class="panel-body">
  {#if nd.length}
    <Section title={tn(nd.length, 'Concept', '{n} concepts')}>
      {#if nd.length === 1}
        <textarea class="field" rows="2" placeholder={t('Label')} value={nd[0].label} oninput={(e) => setNode({ label: e.currentTarget.value })}></textarea>
        {@const twin = app.twinOf(nodeIds[0], nd[0].label)}
        {#if twin}
          <div class="dup-note">
            <span>{t('Another concept has the same label.')}</span>
            <button class="btn small" title={t('Join the two concepts: links move over, the duplicate is removed (undo with ⌘/Ctrl Z)')} onclick={() => app.mergeDuplicates([{ label: nd[0].label, ids: [twin.id, nodeIds[0]] }])}>{t('Merge')}</button>
          </div>
        {/if}
        {#if typeof nd[0].count === 'number'}
          {@render sources(nd[0])}
          {#if Array.isArray(nd[0].variants)}<p class="hint">{t('Also written as: {labels}', { labels: (nd[0].variants as string[]).join(', ') })}</p>{/if}
        {/if}
      {/if}
    </Section>
    <Section title={t('Shape')}>
      <Segmented options={shapes.map((s) => ({ value: s, title: t(SHAPE_NAMES[s]) }))} value={common(nd, 'shape')} onchange={(shape) => setNode({ shape })} item={shapeIcon} />
    </Section>
    <Section title={t('Color')}>
      <div class="themes">
        {#each THEMES as th (th.name)}
          <button
            class="theme"
            class:active={common(nd, 'fill') === th.fill && common(nd, 'stroke') === th.stroke}
            title={t(th.name)}
            style:background={th.fill}
            style:border-color={th.stroke}
            style:color={th.text}
            onclick={() => setNode({ fill: th.fill, stroke: th.stroke, textColor: th.text })}
          >Aa</button>
        {/each}
      </div>
      <span class="label">{t('Custom fill')}</span>
      <Swatches colors={[]} value={common(nd, 'fill')} onchange={(fill) => setNode({ fill })} />
    </Section>
    <Section title={t('Outline')}><Swatches colors={STROKES} value={common(nd, 'stroke')} onchange={(stroke) => setNode({ stroke })} /></Section>
    <Section title={t('Text')}>
      {#snippet aside()}<span class="muted">{common(nd, 'fontSize') ?? '–'} px</span>{/snippet}
      <input type="range" min="10" max="48" value={common(nd, 'fontSize') ?? 15} oninput={(e) => setNode({ fontSize: +e.currentTarget.value })} />
      <Swatches colors={['#0f172a', '#475569', '#ffffff', '#be123c', '#1d4ed8', '#047857']} value={common(nd, 'textColor')} onchange={(textColor) => setNode({ textColor })} />
    </Section>
    <Section title={t('Image')}>
      {#snippet info()}
        <p>{t('Show a picture inside the concept, alone or with its label.')}</p>
        <p>{t('The label is still used for analysis and comparison, even when only the image is shown.')}</p>
      {/snippet}
      <input bind:this={fileInput} type="file" accept="image/*" hidden onchange={(e) => { const f = e.currentTarget.files?.[0]; if (f) app.setImage(nodeIds, f); e.currentTarget.value = ''; }} />
      <div class="row">
        <button class="btn" onclick={() => fileInput?.click()}>{hasImage ? t('Replace image…') : t('Upload image…')}</button>
        {#if hasImage}<button class="btn ghost-btn" onclick={() => setNode({ image: undefined })}>{t('Remove')}</button>{/if}
      </div>
      {#if hasImage}
        <Segmented
          options={[{ value: 'image', label: t('Image only') }, { value: 'caption', label: t('With label') }]}
          value={common(nd, 'imageMode') ?? 'image'}
          onchange={(imageMode) => setNode({ imageMode })}
        />
      {/if}
    </Section>
  {:else if ed.length}
    <Section title={tn(ed.length, 'Proposition', '{n} links')}>
      {#if ed.length === 1}
        <input class="field" placeholder={t('Linking phrase')} value={ed[0].label} oninput={(e) => setEdge({ label: e.currentTarget.value })} />
        {#if typeof ed[0].count === 'number'}
          {@render sources(ed[0])}
          {#if Array.isArray(ed[0].phrases) && ed[0].phrases.length > 1}
            <div class="agg-in">
              <span class="hint">{t('Linking phrases')}:</span>
              <span class="agg-in-list">
                {#each ed[0].phrases as { label: string; count: number }[] as p (p.label)}<span class="chip small static">{p.label} <span class="muted">{p.count}</span></span>{/each}
              </span>
            </div>
          {/if}
        {/if}
      {/if}
    </Section>
    <Section title={t('Direction')}>
      <Segmented
        options={[{ value: 'none', label: '—', title: t('No direction') }, { value: 'forward', label: '→', title: t('From first to second concept') }, { value: 'both', label: '↔', title: t('Both directions') }]}
        value={common(ed, 'direction')}
        onchange={(direction) => setEdge({ direction })}
      />
    </Section>
    <Section title={t('Line')}>
      {#snippet aside()}<span class="muted">{common(ed, 'width') ?? '–'} px</span>{/snippet}
      <input type="range" min="1" max="8" step="0.5" value={common(ed, 'width') ?? 1.5} oninput={(e) => setEdge({ width: +e.currentTarget.value })} />
      <Swatches colors={LINK_COLORS} value={common(ed, 'color')} onchange={(color) => setEdge({ color })} />
    </Section>
    <Section title={t('Label size')}>
      {#snippet aside()}<span class="muted">{common(ed, 'fontSize') ?? '–'} px</span>{/snippet}
      <input type="range" min="10" max="32" value={common(ed, 'fontSize') ?? 12} oninput={(e) => setEdge({ fontSize: +e.currentTarget.value })} />
    </Section>
  {:else if app.meta}
    {#if app.duplicates.length}
      <div class="dup-note">
        <span>
          {t('Appears more than once:')}
          {#each app.duplicates as d, i (d.ids[0])}{i ? ', ' : ' '}<button class="link-btn" title={t('Show on map')} onclick={() => app.focusElement(d.ids[0])}>{d.label}</button> ({d.ids.length}){/each}
        </span>
        <button class="btn small" title={t('Join concepts with the same label: links move over, duplicates are removed (undo with ⌘/Ctrl Z)')} onclick={() => app.mergeDuplicates()}>{t('Merge all')}</button>
      </div>
    {/if}
    {#if agg}
      {@const total = agg.maps.length}
      <Section title={t('Aggregated map')}>
        {#snippet info()}
          <p>{t('This map combines several maps. Larger concepts and thicker links occur in more of them. The numbers on concepts and links say in how many; darker numbers mean more maps.')}</p>
          <p>{t('The slider hides what only few maps contain. Changing it rebuilds the map from the source maps: positions are kept, other edits are replaced.')}</p>
        {/snippet}
        <label class="inline" for="agg-min">
          <span class="grow">{t('Shown: found in at least')}</span>
          <b class="num">{agg.minCount}/{total}</b>
        </label>
        <input id="agg-min" type="range" min="1" max={total} value={agg.minCount} oninput={(e) => app.setAggregateMin(+e.currentTarget.value)} />
        <label class="check" title={t('Number of maps next to concepts and links; larger concepts and thicker links when found in more maps')}>
          <input type="checkbox" checked={!agg.hideCounts} onchange={(e) => app.setAggregateOption({ hideCounts: !e.currentTarget.checked })} />
          {t('Show how often')}
        </label>
        <p class="hint">
          {tn(app.concepts.length, '{n} concept', '{n} concepts')}, {tn(app.links.length, '{n} link', '{n} links')}
          · {t('of {c} concepts and {l} links in total', { c: agg.nodes.length, l: agg.edges.length })}
        </p>
        {@const merged = agg.nodes.filter((n) => n.variants?.length)}
        {#if merged.length}
          <details class="agg-sources">
            <summary>{tn(merged.length, 'Merged labels ({n} concept)', 'Merged labels ({n} concepts)')}</summary>
            <ul>
              {#each merged as n (n.id)}
                <li><b>{n.label}</b> <span class="muted">← {n.variants!.join(', ')}</span></li>
              {/each}
            </ul>
          </details>
        {/if}
        {@const hasPhrases = agg.edges.some((e) => e.phrases)}
        {@const several = app.links.filter((e) => Array.isArray(e.data?.phrases) && (e.data.phrases as unknown[]).length > 1).length}
        <span class="label">{t('Linking phrases')}</span>
        <Segmented
          value={agg.allPhrases ? 'all' : 'top'}
          disabled={!several}
          onchange={(v) => app.setAggregateOption({ allPhrases: v === 'all' })}
          options={[
            { value: 'top', label: t('Most frequent'), title: t('Each link shows the phrase most maps use') },
            { value: 'all', label: t('All'), title: t('Each link shows all phrases, with how many maps use them') },
          ]}
        />
        <p class="hint">
          {#if !hasPhrases}{t('Made with an earlier version: aggregate the maps again to see all linking phrases.')}
          {:else if several}{tn(several, '{n} link shown has several phrases.', '{n} links shown have several phrases.')}
          {:else}{t('All links shown use a single linking phrase.')}{/if}
        </p>
        <details class="agg-sources">
          <summary>{tn(total, 'Built from {n} map', 'Built from {n} maps')}</summary>
          <ul>
            {#each agg.maps as m, i (i)}
              <li>{m.title}{#if m.from} <span class="muted">· {m.from}</span>{/if}</li>
            {/each}
          </ul>
        </details>
      </Section>
    {/if}
    <Section title={t('Map')}>
      {#snippet info()}
        <p>{@html t('The <b>focus question</b> is the question the map answers, e.g. “How do human activities affect the climate?”. It sets the topic and the scope: which concepts belong in the map and which do not.')}</p>
        <p>{t('Write it down before you start, and check at the end whether the map answers it. In a class, give everyone the same focus question: then the maps can be compared and aggregated.')}</p>
        <p>{t('The assistant uses it as context for its feedback and, when maps are aggregated, to match concepts with the same meaning. An aggregated map takes the most frequent focus question of its maps.')}</p>
      {/snippet}
      <label class="label" for="title">{t('Title')}</label>
      <input id="title" class="field" value={app.meta.title} oninput={(e) => app.setMeta({ title: e.currentTarget.value })} />
      <label class="label" for="fq">{t('Focus question')}</label>
      <textarea
        id="fq"
        class="field"
        rows="3"
        placeholder={t('e.g. How do human activities affect the climate?')}
        value={app.meta.focusQuestion}
        oninput={(e) => app.setMeta({ focusQuestion: e.currentTarget.value })}
      ></textarea>
    </Section>
    <Section title={t('How to draw')}>
      {#if touch}
        <ul class="help">
          <li>{@html t('<b>Double-tap</b> the canvas or tap <b>+</b> to add a concept')}</li>
          <li>{@html t('<b>Drag from a dot</b> on a concept to link it; drop on empty space to create a new concept')}</li>
          <li>{@html t('<b>Double-tap</b> a concept or link to edit its text')}</li>
          <li>{@html t('<b>Select</b> a concept or link to change its shape, color and text here')}</li>
          <li><Icon name="select" size={14} /> {@html t('<b>Select several</b>: tap elements or drag a box on empty space')}</li>
          <li><Icon name="trash" size={14} /> {t('deletes the selection')} · ↶ {t('undo')} · ↷ {t('redo')}</li>
        </ul>
      {:else}
        <ul class="help">
          <li>{@html t('<b>Double-click</b> the canvas to add a concept')}</li>
          <li>{@html t('<b>Drag from a dot</b> on a concept to link it; drop on empty space to create a new concept')}</li>
          <li>{@html t('<b>Double-click</b> a concept or link to edit its text')}</li>
          <li>{@html t('<b>Select</b> a concept or link to change its shape, color and text here')}</li>
          <li><kbd>N</kbd> {t('new concept')} · <kbd>Enter</kbd> {t('edit selection')} · <kbd>Del</kbd> {t('delete')}</li>
          <li><kbd>⌘/Ctrl Z</kbd> {t('undo')} · <kbd>⇧⌘/Ctrl Z</kbd> {t('redo')} · <kbd>⌘/Ctrl D</kbd> {t('duplicate')}</li>
          <li>{@html t('<b>Shift-click</b> to add to the selection, <b>Shift-drag</b> to draw a box')}</li>
          <li><Icon name="select" size={14} /> <Icon name="trash" size={14} /> {t('Selecting several and deleting also work from the toolbar')}</li>
        </ul>
      {/if}
    </Section>
  {/if}
</div>
