<!-- Properties of the current selection, or of the map itself. -->
<script lang="ts">
  import { app } from '../state.svelte';
  import { LINK_COLORS, STROKES, THEMES, type ConceptData, type Direction, type LinkData, type Shape } from '../model';
  import Section from '../ui/Section.svelte';
  import Segmented from '../ui/Segmented.svelte';
  import Swatches from '../ui/Swatches.svelte';

  const shapes: Shape[] = ['rounded', 'rectangle', 'ellipse', 'diamond', 'hexagon'];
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
</script>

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
    <Section title={nd.length === 1 ? 'Concept' : `${nd.length} concepts`}>
      {#if nd.length === 1}
        <textarea class="field" rows="2" placeholder="Label" value={nd[0].label} oninput={(e) => setNode({ label: e.currentTarget.value })}></textarea>
      {/if}
    </Section>
    <Section title="Shape">
      <Segmented options={shapes.map((s) => ({ value: s, title: s }))} value={common(nd, 'shape')} onchange={(shape) => setNode({ shape })} item={shapeIcon} />
    </Section>
    <Section title="Color">
      <div class="themes">
        {#each THEMES as t (t.name)}
          <button
            class="theme"
            class:active={common(nd, 'fill') === t.fill && common(nd, 'stroke') === t.stroke}
            title={t.name}
            style:background={t.fill}
            style:border-color={t.stroke}
            style:color={t.text}
            onclick={() => setNode({ fill: t.fill, stroke: t.stroke, textColor: t.text })}
          >Aa</button>
        {/each}
      </div>
      <span class="label">Custom fill</span>
      <Swatches colors={[]} value={common(nd, 'fill')} onchange={(fill) => setNode({ fill })} />
    </Section>
    <Section title="Outline"><Swatches colors={STROKES} value={common(nd, 'stroke')} onchange={(stroke) => setNode({ stroke })} /></Section>
    <Section title="Text">
      {#snippet aside()}<span class="muted">{common(nd, 'fontSize') ?? '–'} px</span>{/snippet}
      <input type="range" min="10" max="48" value={common(nd, 'fontSize') ?? 15} oninput={(e) => setNode({ fontSize: +e.currentTarget.value })} />
      <Swatches colors={['#0f172a', '#475569', '#ffffff', '#be123c', '#1d4ed8', '#047857']} value={common(nd, 'textColor')} onchange={(textColor) => setNode({ textColor })} />
    </Section>
    <Section title="Image">
      {#snippet info()}
        <p>Show a picture inside the concept, alone or with its label.</p>
        <p>The label is still used for analysis and comparison, even when only the image is shown.</p>
      {/snippet}
      <input bind:this={fileInput} type="file" accept="image/*" hidden onchange={(e) => { const f = e.currentTarget.files?.[0]; if (f) app.setImage(nodeIds, f); e.currentTarget.value = ''; }} />
      <div class="row">
        <button class="btn" onclick={() => fileInput?.click()}>{hasImage ? 'Replace image…' : 'Upload image…'}</button>
        {#if hasImage}<button class="btn ghost-btn" onclick={() => setNode({ image: undefined })}>Remove</button>{/if}
      </div>
      {#if hasImage}
        <Segmented
          options={[{ value: 'image', label: 'Image only' }, { value: 'caption', label: 'With label' }]}
          value={common(nd, 'imageMode') ?? 'image'}
          onchange={(imageMode) => setNode({ imageMode })}
        />
      {/if}
    </Section>
  {:else if ed.length}
    <Section title={ed.length === 1 ? 'Proposition' : `${ed.length} links`}>
      {#if ed.length === 1}
        <input class="field" placeholder="Linking phrase" value={ed[0].label} oninput={(e) => setEdge({ label: e.currentTarget.value })} />
      {/if}
    </Section>
    <Section title="Direction">
      <Segmented
        options={[{ value: 'none', label: '—' }, { value: 'forward', label: '→' }, { value: 'both', label: '↔' }]}
        value={common(ed, 'direction')}
        onchange={(direction) => setEdge({ direction })}
      />
    </Section>
    <Section title="Line">
      {#snippet aside()}<span class="muted">{common(ed, 'width') ?? '–'} px</span>{/snippet}
      <input type="range" min="1" max="8" step="0.5" value={common(ed, 'width') ?? 1.5} oninput={(e) => setEdge({ width: +e.currentTarget.value })} />
      <Swatches colors={LINK_COLORS} value={common(ed, 'color')} onchange={(color) => setEdge({ color })} />
    </Section>
    <Section title="Label size">
      {#snippet aside()}<span class="muted">{common(ed, 'fontSize') ?? '–'} px</span>{/snippet}
      <input type="range" min="10" max="32" value={common(ed, 'fontSize') ?? 12} oninput={(e) => setEdge({ fontSize: +e.currentTarget.value })} />
    </Section>
  {:else if app.meta}
    <Section title="Map">
      {#snippet info()}
        <p>The <b>focus question</b> is the question the map answers. It keeps the map on topic, and the assistant uses it as context for its feedback.</p>
      {/snippet}
      <label class="label" for="title">Title</label>
      <input id="title" class="field" value={app.meta.title} oninput={(e) => app.setMeta({ title: e.currentTarget.value })} />
      <label class="label" for="fq">Focus question</label>
      <textarea
        id="fq"
        class="field"
        rows="3"
        placeholder="e.g. How do human activities affect the climate?"
        value={app.meta.focusQuestion}
        oninput={(e) => app.setMeta({ focusQuestion: e.currentTarget.value })}
      ></textarea>
    </Section>
    <p class="hint">Select a concept or link to change its shape, color and text.</p>
    <Section title="How to draw">
      <ul class="help">
        <li><b>Double-click</b> the canvas to add a concept</li>
        <li><b>Drag from a dot</b> on a concept to link it; drop on empty space to create a new concept</li>
        <li><b>Double-click</b> a concept or link to edit its text</li>
        <li><kbd>N</kbd> new concept · <kbd>Enter</kbd> edit selection · <kbd>Del</kbd> delete</li>
        <li><kbd>⌘/Ctrl Z</kbd> undo · <kbd>⇧⌘/Ctrl Z</kbd> redo · <kbd>⌘/Ctrl D</kbd> duplicate</li>
        <li><b>Shift-drag</b> to select several elements</li>
      </ul>
    </Section>
  {/if}
</div>
