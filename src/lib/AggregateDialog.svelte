<!-- Choose maps (or a group) to aggregate into one, and how concepts and links are matched. -->
<script lang="ts">
  import { app } from './state.svelte';
  import { DEFAULT_AGGREGATE, type AggregateOptions } from './aggregate';
  import { fmtDate, t, tn } from './i18n.svelte';
  import Dialog from './ui/Dialog.svelte';
  import Info from './ui/Info.svelte';
  import Segmented from './ui/Segmented.svelte';
  import ModelPicker from './ModelPicker.svelte';

  let { onclose }: { onclose: () => void } = $props();

  /** Maps that can be aggregated: not themselves aggregated. */
  const sources = $derived(app.library.filter((m) => !m.aggregate));
  const ofGroup = (g: string) => sources.filter((m) => m.group === g).map((m) => m.id);

  let selected = $state<string[]>(app.dialogGroup ? ofGroup(app.dialogGroup) : []);
  let opt = $state<AggregateOptions>({ ...DEFAULT_AGGREGATE });
  let title = $state('');
  let busy = $state(false);

  /** The group whose maps are exactly the selection (for the title and where the result goes). */
  const group = $derived(app.groups.find((g) => { const ids = ofGroup(g); return ids.length === selected.length && ids.every((id) => selected.includes(id)); }));
  const all = $derived(selected.length === sources.length && sources.length > 0);
  const defaultTitle = $derived(group ? t('{group} — aggregated', { group }) : t('Aggregated map ({n} maps)', { n: selected.length }));
  const llmReady = $derived(app.modelStatus === 'ok' && !!app.models?.length);

  const toggle = (id: string) => (selected = selected.includes(id) ? selected.filter((x) => x !== id) : [...selected, id]);

  async function create() {
    busy = true;
    const ok = await app.aggregate(selected, $state.snapshot(opt), title.trim() || defaultTitle, group);
    busy = false;
    if (ok) {
      app.dialogGroup = null;
      onclose();
    }
  }
</script>

<Dialog title={t('Aggregate maps')} {onclose}>
  <p class="dialog-lead">{t('Combine several maps, e.g. those of a class, into one: it shows which concepts and links they share, and how often.')}</p>

  <div class="agg-head">
    <span class="label">{t('Maps')} <span class="count">{selected.length}</span></span>
    <button class="btn small" onclick={() => (selected = all ? [] : sources.map((m) => m.id))}>{all ? t('None') : t('All')}</button>
  </div>
  {#if app.groups.length}
    <div class="agg-groups">
      {#each app.groups as g (g)}
        {@const n = ofGroup(g).length}
        {#if n}
          <button class="chip" class:active={group === g} onclick={() => (selected = ofGroup(g))}>{g} <span class="muted">{n}</span></button>
        {/if}
      {/each}
    </div>
  {/if}
  <ul class="agg-maps">
    {#each sources as m (m.id)}
      <li>
        <label class="check">
          <input type="checkbox" checked={selected.includes(m.id)} onchange={() => toggle(m.id)} />
          <span class="agg-title">{m.title || t('Untitled map')}</span>
          <small class="muted">{m.group ?? ''}{m.group && m.receivedFrom ? ' · ' : ''}{m.receivedFrom ? t('from {name}', { name: m.receivedFrom }) : m.group ? '' : fmtDate(m.updatedAt, { dateStyle: 'medium' })}</small>
        </label>
      </li>
    {/each}
  </ul>

  <div class="agg-head">
    <span class="label">{t('Matching')}</span>
    <Info label={t('About “{title}”', { title: t('Matching') })}>
      <p>{@html t('<b>Exact</b>: concepts with the same label count as one.<br /><b>Allow typos</b>: labels may differ by a few letters.<br /><b>LLM</b>: a language model also merges synonyms and paraphrases, e.g. “global warming” and “climate change”. Merged labels are listed with the result, so you can check them.')}</p>
      <p>{t('Links count as the same when they join the same two concepts. Linking phrases and direction are ignored by default, because they vary a lot between people.')}</p>
    </Info>
  </div>
  <Segmented
    value={opt.matching}
    onchange={(matching: AggregateOptions['matching']) => (opt.matching = matching)}
    options={[
      { value: 'exact', label: t('Exact'), title: t('Labels must be identical') },
      { value: 'typos', label: t('Allow typos'), title: t('Labels may differ by a few letters') },
      { value: 'llm', label: 'LLM', title: t('A language model also matches synonyms and paraphrases') },
    ]}
  />
  {#if opt.matching === 'typos'}
    <label class="inline" title={t('Applies to concepts and, if they must match, linking phrases')}>
      <span class="grow">{t('Allowed typos')}</span>
      <input type="range" min="1" max="3" bind:value={opt.typos} />
      <b class="num">{opt.typos}</b>
    </label>
  {/if}
  {#if opt.matching === 'llm'}
    <div class="llm-box"><ModelPicker compact /></div>
  {/if}
  <label class="check" title={t('“Climate” matches “climate”')}><input type="checkbox" bind:checked={opt.ignoreCase} /> {t('Ignore upper/lower case')}</label>
  <label class="check" title={t('A link only counts when its linking phrase matches too')}><input type="checkbox" bind:checked={opt.edgeLabels} /> {t('Linking phrases must match')}</label>
  <label class="check" title={t('A link only counts when it points the same way')}><input type="checkbox" bind:checked={opt.direction} /> {t('Direction must match')}</label>

  <label class="label" for="agg-title">{t('Title')}</label>
  <input id="agg-title" class="field" bind:value={title} placeholder={defaultTitle} />

  {#snippet footer()}
    <button class="btn ghost-btn" disabled={busy} onclick={onclose}>{t('Cancel')}</button>
    <button
      class="btn primary"
      disabled={selected.length < 2 || busy || (opt.matching === 'llm' && !llmReady)}
      onclick={create}
      title={selected.length < 2 ? t('Choose at least two maps.') : opt.matching === 'llm' && !llmReady ? t('No language model connected') : ''}
    >
      {#if busy}<span class="spinner"></span>{/if}
      {busy ? (opt.matching === 'llm' ? t('The model is matching…') : t('Aggregating…')) : tn(selected.length, 'Aggregate {n} map', 'Aggregate {n} maps')}
    </button>
  {/snippet}
</Dialog>
