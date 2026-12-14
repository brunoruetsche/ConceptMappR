<!-- Compare the current map with a reference (e.g. expert) map. -->
<script lang="ts">
  import { app } from '../state.svelte';
  import { nodeText } from '../model';
  import type { MatchingType } from '../analysis';
  import Section from '../ui/Section.svelte';
  import Icon from '../ui/Icon.svelte';
  import Segmented from '../ui/Segmented.svelte';
  import ModelPicker from '../ModelPicker.svelte';
  import { fmtDate, t } from '../i18n.svelte';

  let fileInput: HTMLInputElement;
  const r = $derived(app.comparison);
  const ref = $derived(app.refMap);
  const o = $derived(app.cmpOpt);
  const set = (patch: Partial<typeof app.cmpOpt>) => (app.cmpOpt = { ...o, ...patch });

  const refLabel = (id: string) => nodeText(ref!.nodes.find((n) => n.id === id)!.data);
  const ownLabel = (id: string) => nodeText(app.concepts.find((n) => n.id === id)!.data);
  /** Direction marks around a linking phrase: — none, → forward, ←…→ both. */
  const arrows = (d?: string) => (d === 'both' ? ['←', '→'] : d === 'none' ? ['—', '—'] : ['—', '→']);
  const prop = (l: (id: string) => string, e: { source: string; target: string; data?: { label: string; direction?: string } }) => {
    const [a, b] = arrows(e.data?.direction);
    return `${l(e.source)} ${a} ${e.data?.label || '…'} ${b} ${l(e.target)}`;
  };

  const extraNodes = $derived(r ? app.concepts.filter((n) => r.nodeStatus[n.id] === 'extra') : []);
  const extraEdges = $derived(r ? app.links.filter((e) => r.edgeStatus[e.id] === 'extra') : []);
  /** Dismissed suggestions go to the end of the list. */
  function byDismissed<T>(kind: 'node' | 'edge', list: T[], id: (x: T) => string = (x) => x as string): T[] {
    return [...list].sort((a, b) => Number(app.isDismissed(kind, id(a))) - Number(app.isDismissed(kind, id(b))));
  }
  const missingEdges = $derived(r && ref ? r.missingEdges.map((id) => ref.edges.find((e) => e.id === id)!).filter(Boolean) : []);
  const fuzzy = $derived(r ? app.concepts.filter((n) => r.matchKind[n.id] === 'typo') : []);
  /** Links whose linking phrase matches only within the allowed typos: own link and the reference phrase. */
  const fuzzyLinks = $derived(
    r && ref
      ? app.links
          .filter((e) => r.edgeKind[e.id] === 'typo')
          .map((e) => ({ e, phrase: ref.edges.find((x) => x.id === r.edgeMatchedTo[e.id])?.data.label ?? '' }))
      : [],
  );
  // Only the LLM pairs that actually changed the result.
  const llmConcepts = $derived(
    r ? Object.entries(r.matchedTo).filter(([own]) => r.matchKind[own] === 'llm') : [],
  );
  const llmProps = $derived(
    app.llmMatches && ref && r
      ? Object.entries(app.llmMatches.propositions)
          .filter(([own]) => r.edgeKind[own] === 'llm')
          .map(([own, rid]) => [app.links.find((e) => e.id === own), ref.edges.find((e) => e.id === rid)] as const)
          .filter(([a, b]) => a && b)
      : [],
  );
  /**
   * The four scores, split like the colors on the map: exactly the same (green),
   * similar via typos or the LLM (blue), and the rest: missing from my map
   * (reference scores) or only in my map (own scores).
   */
  type Score = { label: string; exact: number; similar: number; rest: number; total: number; rest_kind: 'missing' | 'extra' };
  const scores = $derived.by((): Score[] => {
    if (!r || !ref) return [];
    const exactNode = (id: string) => r.matchKind[id] === 'exact';
    const exactEdge = (e: { id: string; source: string; target: string }) =>
      r.edgeStatus[e.id] === 'shared' && r.edgeKind[e.id] === 'concepts' && exactNode(e.source) && exactNode(e.target);
    // How each reference element is present: exactly if any own element matches it exactly.
    const refNodes = new Map<string, boolean>();
    for (const [own, rid] of Object.entries(r.matchedTo)) refNodes.set(rid, refNodes.get(rid) || exactNode(own));
    const refEdges = new Map<string, boolean>();
    for (const e of app.links) {
      const rid = r.edgeMatchedTo[e.id];
      if (rid) refEdges.set(rid, refEdges.get(rid) || exactEdge(e));
    }
    const count = (m: Map<string, boolean>) => [...m.values()].filter(Boolean).length;
    const ownShared = app.concepts.filter((n) => r.nodeStatus[n.id] === 'shared');
    const ownSharedE = app.links.filter((e) => r.edgeStatus[e.id] === 'shared');
    const part = (label: string, exact: number, shared: number, total: number, rest_kind: Score['rest_kind']): Score => ({
      label, exact, similar: shared - exact, rest: total - shared, total, rest_kind,
    });
    return [
      part(t('Reference concepts covered'), count(refNodes), refNodes.size, ref.nodes.length, 'missing'),
      part(t('Reference propositions covered'), count(refEdges), refEdges.size, ref.edges.length, 'missing'),
      part(t('Own concepts in reference'), ownShared.filter((n) => exactNode(n.id)).length, ownShared.length, app.concepts.length, 'extra'),
      part(t('Own propositions in reference'), ownSharedE.filter(exactEdge).length, ownSharedE.length, app.links.length, 'extra'),
    ];
  });
  const share = (n: number, total: number) => (total ? (n / total) * 100 : 0);
</script>

{#snippet adoptButton(id: string, label: string)}
  {#if app.twinOf(id, label)}
    <button class="btn small" title={t('Your map already has “{label}”: merge this concept into it', { label })} onclick={() => app.adoptReference([id])}>{t('Merge')}</button>
  {:else}
    <button class="btn small" title={t('Rename to “{label}”', { label })} onclick={() => app.adoptReference([id])}>{t('Adopt')}</button>
  {/if}
{/snippet}

<div class="panel-body">
  <Section title={t('Reference map')}>
    {#snippet info()}
      <p>{t("Your map is compared with a reference: for example an expert map, a classmate's map, or a saved version of your own map.")}</p>
      <p>{t('Concepts on your map are colored by the result, and what is missing can be shown on the map as dashed suggestions.')}</p>
    {/snippet}
    <select class="field" value={app.refId} onchange={(e) => app.setReference(e.currentTarget.value)}>
      <option value="">{t('Choose a map…')}</option>
      {#if app.versions.length}
        <optgroup label={t('Saved versions of this map')}>
          {#each app.versions as v (v.at)}
            <option value="version:{v.at}">{fmtDate(v.at)} · {app.versionLabel(v)}</option>
          {/each}
        </optgroup>
      {/if}
      <optgroup label={t('Other maps')}>
        {#each app.library.filter((m) => m.id !== app.meta?.id) as m (m.id)}
          <option value={m.id}>{m.title}</option>
        {/each}
      </optgroup>
    </select>
    <input
      bind:this={fileInput}
      type="file"
      hidden
      accept=".csv,.tsv,.txt,.xlsx,.cxl,.json"
      onchange={async (e) => {
        const f = e.currentTarget.files?.[0];
        e.currentTarget.value = '';
        if (!f) return;
        const m = await app.importFiles([f], false);
        if (m) app.setReference(m.id);
      }}
    />
    <button class="btn link-btn" title={t('Add a map file to your library and use it as reference')} onclick={() => fileInput.click()}>{t('or import a reference file…')}</button>
  </Section>

  <Section title={t('Matching')}>
    {#snippet info()}
      <p>{t('How concepts of your map are paired with concepts of the reference:')}</p>
      <p>{@html t('<b>Exact</b>: the labels must be identical.<br /><b>Allow typos</b>: labels may differ by a few letters; swapped letters count as one typo.<br /><b>LLM</b>: a language model also pairs synonyms and paraphrases. Exact matches are always kept; review the pairs it adds.')}</p>
      <p>{t('A link counts as shared when both of its concepts match. The options below make this stricter.')}</p>
    {/snippet}
    <Segmented
      value={o.matching}
      onchange={(matching: MatchingType) => set({ matching })}
      options={[
        { value: 'exact', label: t('Exact'), title: t('Labels must be identical') },
        { value: 'typos', label: t('Allow typos'), title: t('Labels may differ by a few letters') },
        { value: 'llm', label: 'LLM', title: t('A language model also matches synonyms and paraphrases') },
      ]}
    />
    {#if o.matching === 'typos'}
      <label class="inline" title={t('Applies to concepts and, if they must match, linking phrases')}>
        <span class="grow">{t('Allowed typos')}</span>
        <input type="range" min="1" max="5" value={o.distance} oninput={(e) => set({ distance: +e.currentTarget.value })} />
        <b class="num">{o.distance}</b>
      </label>
    {/if}
    <label class="check" title={t('“Climate” matches “climate”')}><input type="checkbox" checked={o.ignoreCase} onchange={(e) => set({ ignoreCase: e.currentTarget.checked })} /> {t('Ignore upper/lower case')}</label>
    <label class="check" title={t('A link only counts when its linking phrase matches too')}><input type="checkbox" checked={o.edgeLabels} onchange={(e) => set({ edgeLabels: e.currentTarget.checked })} /> {t('Linking phrases must match')}</label>
    <label class="check" title={t('A link only counts when it points the same way')}><input type="checkbox" checked={o.direction} onchange={(e) => set({ direction: e.currentTarget.checked })} /> {t('Direction must match')}</label>

    {#if o.matching === 'llm'}
      <div class="llm-box">
        <ModelPicker compact />
        <button class="btn primary" disabled={!ref || app.llmBusy} onclick={() => app.runLlmMatching()}>
          {app.llmBusy ? t('Matching…') : app.llmMatches ? t('Run LLM matching again') : t('Run LLM matching')}
        </button>
        {#if !ref}<p class="hint">{t('Choose a reference map first.')}</p>{/if}
        {#if app.llmStale}<p class="hint warn">{t('The map has changed since the last run.')}</p>{/if}
        {#if app.llmError}<p class="hint error">{app.llmError}</p>{/if}
      </div>
    {/if}
  </Section>

  {#if r && ref}
    <Section title={t('Scores')}>
      {#snippet info()}
        <p>{@html t('<b>Reference … covered</b>: how much of the reference your map contains.')}</p>
        <p>{@html t('<b>Own … in reference</b>: how much of your map also appears in the reference. A low value is not necessarily wrong: your map may contain valid ideas the reference lacks.')}</p>
        <p>{t('The bars use the colors of the map: green = the same, blue = similar (typos or LLM), orange = only in my map, dashed = missing. Hover over a bar for the numbers.')}</p>
      {/snippet}
      <div class="scores">
        {#each scores as sc (sc.label)}
          <div
            class="score"
            title={sc.rest_kind === 'missing'
              ? t('{a} shared · {b} similar · {c} missing', { a: sc.exact, b: sc.similar, c: sc.rest })
              : t('{a} shared · {b} similar · {c} only in my map', { a: sc.exact, b: sc.similar, c: sc.rest })}
          >
            <div class="score-head"><span>{sc.label}</span><b>{Math.round(share(sc.exact + sc.similar, sc.total))}%</b></div>
            <div class="bar stacked" class:missing={sc.rest_kind === 'missing'}>
              <span class="seg exact" style:width="{share(sc.exact, sc.total)}%"></span>
              <span class="seg similar" style:width="{share(sc.similar, sc.total)}%"></span>
              {#if sc.rest_kind === 'extra'}<span class="seg extra" style:width="{share(sc.rest, sc.total)}%"></span>{/if}
            </div>
          </div>
        {/each}
      </div>
      <p class="cmp-key" title={t('Links on the map use the same colors. Missing concepts and links are listed below, with “Show on map”.')}>
        <span><i style:background="var(--ok)"><Icon name="check" size={11} weight={3.5} /></i>{t('shared')}</span>
        <span><i style:background="var(--fuzzy)"><Icon name="approx" size={11} weight={3.5} /></i>{t('similar')}</span>
        <span><i style:background="var(--extra)"><Icon name="unequal" size={11} weight={3.5} /></i>{t('only in my map')}</span>
      </p>
    </Section>

    {#if fuzzy.length || fuzzyLinks.length}
      <Section title={t('Similar')} count={fuzzy.length + fuzzyLinks.length}>
        {#snippet info()}
          <p>{t('Concepts and linking phrases that match the reference despite small differences in spelling.')}</p>
          <p>{@html t('<b>Adopt</b> renames your concept to the reference wording. <b>Merge</b> appears instead when your map already has a concept with that wording: the two become one. Both can be undone with ⌘/Ctrl Z.')}</p>
        {/snippet}
        {#snippet aside()}
          <button class="btn small" title={t('Rename all to the reference wording; merge where your map already has it')} onclick={() => app.adoptReference([...fuzzy.map((n) => n.id), ...fuzzyLinks.map((x) => x.e.id)])}>{t('Adopt all')}</button>
        {/snippet}
        <ul class="cmp-list">
          {#each fuzzy as n (n.id)}
            <li class="similar">
              <button class="cmp-item" title={t('Show on map')} onclick={() => app.focusElement(n.id)}>
                <i class="dot"></i><span>{nodeText(n.data)} <span class="approx">≈</span> <span class="muted">{refLabel(r.matchedTo[n.id])}</span></span>
              </button>
              {@render adoptButton(n.id, refLabel(r.matchedTo[n.id]))}
            </li>
          {/each}
          {#each fuzzyLinks as { e, phrase } (e.id)}
            <li class="similar">
              <button class="cmp-item" title={t('Show on map')} onclick={() => app.focusElement(e.id)}>
                <i class="dot"></i>{@render propText(ownLabel, e)}<span><span class="approx">≈</span> <span class="muted">{phrase}</span></span>
              </button>
              {#if app.links.some((x) => x.id !== e.id && x.data!.label.trim().toLowerCase() === phrase.trim().toLowerCase() && ((x.source === e.source && x.target === e.target) || (x.source === e.target && x.target === e.source)))}
                <button class="btn small" title={t('This link already exists with “{label}”: merge them', { label: phrase })} onclick={() => app.adoptReference([e.id])}>{t('Merge')}</button>
              {:else}
                <button class="btn small" title={t('Use the linking phrase “{label}”', { label: phrase })} onclick={() => app.adoptReference([e.id])}>{t('Adopt')}</button>
              {/if}
            </li>
          {/each}
        </ul>
      </Section>
    {/if}

    {#if o.matching === 'llm' && (llmConcepts.length || llmProps.length)}
      <Section title={t('Matched by the LLM')} count={llmConcepts.length + llmProps.length}>
        {#snippet info()}
          <p>{t('Pairs the language model found to mean the same. Remove a pair with ✕ if it is wrong.')}</p>
          <p>{@html t('<b>Adopt</b> uses the reference wording in your map; <b>Merge</b> joins your concept with one that already has that wording (undo with ⌘/Ctrl Z).')}</p>
        {/snippet}
        {#snippet aside()}
          <button class="btn small" title={t('Rename all to the reference wording; merge where your map already has it')} onclick={() => app.adoptReference([...llmConcepts.map(([o]) => o), ...llmProps.filter(([a, b]) => a!.data!.label !== b!.data.label).map(([a]) => a!.id)])}>{t('Adopt all')}</button>
        {/snippet}
        <ul class="cmp-list">
          {#each llmConcepts as [own, rid] (own)}
            <li class="similar">
              <button class="cmp-item" title={app.llmMatches?.notes[own] || t('Show on map')} onclick={() => app.focusElement(own)}>
                <i class="dot"></i><span>{ownLabel(own)} <span class="approx">≈</span> <span class="muted">{refLabel(rid)}</span></span>
              </button>
              {@render adoptButton(own, refLabel(rid))}
              <button class="icon-x" title={t('Not a match')} onclick={() => app.rejectLlmMatch(own)}>✕</button>
            </li>
          {/each}
          {#each llmProps as [own, rp] (own!.id)}
            <li class="similar">
              <button class="cmp-item" title={t('Show on map')} onclick={() => app.focusElement(own!.id)}>
                <i class="dot"></i><span>{prop(ownLabel, own!)} <span class="approx">≈</span> <span class="muted">{prop(refLabel, rp!)}</span></span>
              </button>
              {#if own!.data!.label !== rp!.data.label}
                <button class="btn small" title={t('Use the linking phrase “{label}”', { label: rp!.data.label })} onclick={() => app.adoptReference([own!.id])}>{t('Adopt')}</button>
              {/if}
              <button class="icon-x" title={t('Not a match')} onclick={() => app.rejectLlmMatch(own!.id)}>✕</button>
            </li>
          {/each}
        </ul>
      </Section>
    {/if}

    {#snippet propText(label: (id: string) => string, e: { source: string; target: string; data?: { label: string; direction?: string } })}
      {@const [a, b] = arrows(e.data?.direction)}
      <span>{label(e.source)} <span class="phrase">{a} {e.data?.label || '…'} {b}</span> {label(e.target)}</span>
    {/snippet}

    <Section title={t('Missing from my map')} count={r.missingNodes.length + missingEdges.length}>
      {#snippet info()}
        <p>{t('Concepts and links of the reference that your map does not have yet. Click one to see where it would go.')}</p>
        <p>{@html t('<b>Show on map</b> adds all of them as dashed suggestions that you can accept (✓) or dismiss (✕).')}</p>
        <p>{@html t('<b>Hide</b> removes the suggestions again. Accepted ones are part of your map (undo with ⌘/Ctrl Z); dismissed ones stay faded in the list until you bring them back.')}</p>
      {/snippet}
      {#snippet aside()}
        {#if r.missingNodes.length || missingEdges.length}
          {#if app.showingMissing}
            <button class="btn small" title={t('Remove the dashed suggestions from the map. What you accepted stays.')} onclick={() => app.hideMissing()}>{t('Hide')}</button>
          {:else}
            <button class="btn small" title={t('Show everything missing as dashed suggestions')} onclick={() => app.showMissing()}>{t('Show on map')}</button>
          {/if}
        {/if}
      {/snippet}
      {#if r.missingNodes.length || missingEdges.length}
        {#if r.missingNodes.length}
          <h4 class="cmp-sub">{t('Concepts')}</h4>
          <ul class="cmp-list">
            {#each byDismissed('node', r.missingNodes) as id (id)}
              {@const off = app.isDismissed('node', id)}
              <li class="missing" class:dismissed={off}>
                <button class="cmp-item" disabled={off} title={off ? t('Dismissed') : t('Show on map')} onclick={() => app.focusReference('node', id)}><i class="dot"></i><span>{refLabel(id)}</span></button>
                {#if off}<button class="btn small ghost-btn restore" title={t('Show this suggestion on the map again')} onclick={() => app.focusReference('node', id)}>{t('Bring back')}</button>{/if}
              </li>
            {/each}
          </ul>
        {/if}
        {#if missingEdges.length}
          <h4 class="cmp-sub">{t('Links')}</h4>
          <ul class="cmp-list">
            {#each byDismissed('edge', missingEdges, (x) => x.id) as e (e.id)}
              {@const off = app.isDismissed('edge', e.id)}
              <li class="missing" class:dismissed={off}>
                <button class="cmp-item" disabled={off} title={off ? t('Dismissed') : t('Show on map')} onclick={() => app.focusReference('edge', e.id)}><i class="dot"></i>{@render propText(refLabel, e)}</button>
                {#if off}<button class="btn small ghost-btn restore" title={t('Show this suggestion on the map again')} onclick={() => app.focusReference('edge', e.id)}>{t('Bring back')}</button>{/if}
              </li>
            {/each}
          </ul>
        {/if}
      {:else}
        <p class="cmp-empty">{t('Nothing missing: your map covers the whole reference.')}</p>
      {/if}
    </Section>

    <Section title={t('Only in my map')} count={extraNodes.length + extraEdges.length}>
      {#snippet info()}
        <p>{@html t('Concepts and links of your map that the reference does not have. They can be valid additions, or a sign of a different wording: try <b>Allow typos</b> or <b>LLM</b> matching.')}</p>
      {/snippet}
      {#if extraNodes.length || extraEdges.length}
        {#if extraNodes.length}
          <h4 class="cmp-sub">{t('Concepts')}</h4>
          <ul class="cmp-list">
            {#each extraNodes as n (n.id)}
              <li class="extra"><button class="cmp-item" title={t('Show on map')} onclick={() => app.focusElement(n.id)}><i class="dot"></i><span>{nodeText(n.data)}</span></button></li>
            {/each}
          </ul>
        {/if}
        {#if extraEdges.length}
          <h4 class="cmp-sub">{t('Links')}</h4>
          <ul class="cmp-list">
            {#each extraEdges as e (e.id)}
              <li class="extra"><button class="cmp-item" title={t('Show on map')} onclick={() => app.focusElement(e.id)}><i class="dot"></i>{@render propText(ownLabel, e)}</button></li>
            {/each}
          </ul>
        {/if}
      {:else}
        <p class="cmp-empty">{t('Everything in your map also appears in the reference.')}</p>
      {/if}
    </Section>
  {/if}
</div>
