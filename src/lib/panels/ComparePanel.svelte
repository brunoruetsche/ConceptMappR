<!-- Compare the current map with a reference (e.g. expert) map. -->
<script lang="ts">
  import { app } from '../state.svelte';
  import { nodeText } from '../model';
  import type { MatchingType } from '../analysis';
  import Section from '../ui/Section.svelte';
  import Segmented from '../ui/Segmented.svelte';
  import ModelPicker from '../ModelPicker.svelte';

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
  const missingEdges = $derived(r && ref ? r.missingEdges.map((id) => ref.edges.find((e) => e.id === id)!).filter(Boolean) : []);
  const fuzzy = $derived(r ? app.concepts.filter((n) => r.matchKind[n.id] === 'typo') : []);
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
  const scores = $derived(
    r
      ? ([
          ['Reference concepts covered', r.nodeRecall],
          ['Reference propositions covered', r.edgeRecall],
          ['Own concepts in reference', r.nodePrecision],
          ['Own propositions in reference', r.edgePrecision],
        ] as [string, number][])
      : [],
  );
</script>

<div class="panel-body">
  <Section title="Reference map">
    {#snippet info()}
      <p>Your map is compared with a reference: for example an expert map, a classmate's map, or a saved version of your own map.</p>
      <p>Concepts on your map are colored by the result, and what is missing can be shown on the map as dashed suggestions.</p>
    {/snippet}
    <select class="field" value={app.refId} onchange={(e) => app.setReference(e.currentTarget.value)}>
      <option value="">Choose a map…</option>
      {#if app.versions.length}
        <optgroup label="Saved versions of this map">
          {#each app.versions as v (v.at)}
            <option value="version:{v.at}">{new Date(v.at).toLocaleString([], { dateStyle: 'medium', timeStyle: 'short' })} · {v.name}</option>
          {/each}
        </optgroup>
      {/if}
      <optgroup label="Other maps">
        {#each app.library.filter((m) => m.id !== app.meta?.id) as m (m.id)}
          <option value={m.id}>{m.title}</option>
        {/each}
      </optgroup>
    </select>
    <input
      bind:this={fileInput}
      type="file"
      hidden
      accept=".csv,.tsv,.txt,.cxl,.json"
      onchange={async (e) => {
        const f = e.currentTarget.files?.[0];
        e.currentTarget.value = '';
        if (!f) return;
        const m = await app.importFiles([f], false);
        if (m) app.setReference(m.id);
      }}
    />
    <button class="btn link-btn" title="Add a map file to your library and use it as reference" onclick={() => fileInput.click()}>or import a reference file…</button>
  </Section>

  <Section title="Matching">
    {#snippet info()}
      <p>How concepts of your map are paired with concepts of the reference:</p>
      <p><b>Exact</b>: the labels must be identical.<br /><b>Allow typos</b>: labels may differ by a few letters; swapped letters count as one typo.<br /><b>LLM</b>: a language model also pairs synonyms and paraphrases. Exact matches are always kept; review the pairs it adds.</p>
      <p>A link counts as shared when both of its concepts match. The options below make this stricter.</p>
    {/snippet}
    <Segmented
      value={o.matching}
      onchange={(matching: MatchingType) => set({ matching })}
      options={[
        { value: 'exact', label: 'Exact', title: 'Labels must be identical' },
        { value: 'typos', label: 'Allow typos', title: 'Labels may differ by a few letters' },
        { value: 'llm', label: 'LLM', title: 'A language model also matches synonyms and paraphrases' },
      ]}
    />
    {#if o.matching === 'typos'}
      <label class="inline" title="Applies to concepts and, if they must match, linking phrases">
        <span class="grow">Allowed typos</span>
        <input type="range" min="1" max="5" value={o.distance} oninput={(e) => set({ distance: +e.currentTarget.value })} />
        <b class="num">{o.distance}</b>
      </label>
    {/if}
    <label class="check" title="“Climate” matches “climate”"><input type="checkbox" checked={o.ignoreCase} onchange={(e) => set({ ignoreCase: e.currentTarget.checked })} /> Ignore upper/lower case</label>
    <label class="check" title="A link only counts when its linking phrase matches too"><input type="checkbox" checked={o.edgeLabels} onchange={(e) => set({ edgeLabels: e.currentTarget.checked })} /> Linking phrases must match</label>
    <label class="check" title="A link only counts when it points the same way"><input type="checkbox" checked={o.direction} onchange={(e) => set({ direction: e.currentTarget.checked })} /> Direction must match</label>

    {#if o.matching === 'llm'}
      <div class="llm-box">
        <ModelPicker compact />
        <button class="btn primary" disabled={!ref || app.llmBusy} onclick={() => app.runLlmMatching()}>
          {app.llmBusy ? 'Matching…' : app.llmMatches ? 'Run LLM matching again' : 'Run LLM matching'}
        </button>
        {#if !ref}<p class="hint">Choose a reference map first.</p>{/if}
        {#if app.llmStale}<p class="hint warn">The map has changed since the last run.</p>{/if}
        {#if app.llmError}<p class="hint error">{app.llmError}</p>{/if}
      </div>
    {/if}
  </Section>

  {#if r && ref}
    <Section title="Scores">
      {#snippet info()}
        <p><b>Reference … covered</b>: how much of the reference your map contains.</p>
        <p><b>Own … in reference</b>: how much of your map also appears in the reference. A low value is not necessarily wrong: your map may contain valid ideas the reference lacks.</p>
      {/snippet}
      <div class="scores">
        {#each scores as [label, v] (label)}
          <div class="score">
            <div class="score-head"><span>{label}</span><b>{Math.round(v * 100)}%</b></div>
            <div class="bar"><span style:width="{v * 100}%"></span></div>
          </div>
        {/each}
      </div>
      <div class="legend" title="Colors of concepts on the map">
        <span><i style:background="var(--ok)"></i> shared</span>
        <span><i style:background="var(--fuzzy)"></i> similar</span>
        <span><i style:background="var(--extra)"></i> only in my map</span>
        <span><i class="dashed"></i> missing</span>
      </div>
    </Section>

    {#if fuzzy.length}
      <Section title="Similar" count={fuzzy.length}>
        {#snippet info()}
          <p>Concepts that match a reference concept despite small differences in spelling.</p>
          <p><b>Adopt</b> renames your concept to the reference wording (undo with ⌘/Ctrl Z).</p>
        {/snippet}
        {#snippet aside()}
          <button class="btn small" title="Rename all to the reference wording" onclick={() => app.adoptReference(fuzzy.map((n) => n.id))}>Adopt all</button>
        {/snippet}
        <ul class="cmp-list">
          {#each fuzzy as n (n.id)}
            <li class="similar">
              <button class="cmp-item" title="Show on map" onclick={() => app.focusElement(n.id)}>
                <i class="dot"></i><span>{nodeText(n.data)} <span class="approx">≈</span> <span class="muted">{refLabel(r.matchedTo[n.id])}</span></span>
              </button>
              <button class="btn small" title="Rename to “{refLabel(r.matchedTo[n.id])}”" onclick={() => app.adoptReference([n.id])}>Adopt</button>
            </li>
          {/each}
        </ul>
      </Section>
    {/if}

    {#if o.matching === 'llm' && (llmConcepts.length || llmProps.length)}
      <Section title="Matched by the LLM" count={llmConcepts.length + llmProps.length}>
        {#snippet info()}
          <p>Pairs the language model found to mean the same. Remove a pair with ✕ if it is wrong.</p>
          <p><b>Adopt</b> uses the reference wording in your map (undo with ⌘/Ctrl Z).</p>
        {/snippet}
        {#snippet aside()}
          <button class="btn small" title="Rename all to the reference wording" onclick={() => app.adoptReference([...llmConcepts.map(([o]) => o), ...llmProps.filter(([a, b]) => a!.data!.label !== b!.data.label).map(([a]) => a!.id)])}>Adopt all</button>
        {/snippet}
        <ul class="cmp-list">
          {#each llmConcepts as [own, rid] (own)}
            <li class="similar">
              <button class="cmp-item" title={app.llmMatches?.notes[own] || 'Show on map'} onclick={() => app.focusElement(own)}>
                <i class="dot"></i><span>{ownLabel(own)} <span class="approx">≈</span> <span class="muted">{refLabel(rid)}</span></span>
              </button>
              <button class="btn small" title="Rename to “{refLabel(rid)}”" onclick={() => app.adoptReference([own])}>Adopt</button>
              <button class="icon-x" title="Not a match" onclick={() => app.rejectLlmMatch(own)}>✕</button>
            </li>
          {/each}
          {#each llmProps as [own, rp] (own!.id)}
            <li class="similar">
              <button class="cmp-item" title="Show on map" onclick={() => app.focusElement(own!.id)}>
                <i class="dot"></i><span>{prop(ownLabel, own!)} <span class="approx">≈</span> <span class="muted">{prop(refLabel, rp!)}</span></span>
              </button>
              {#if own!.data!.label !== rp!.data.label}
                <button class="btn small" title="Use the linking phrase “{rp!.data.label}”" onclick={() => app.adoptReference([own!.id])}>Adopt</button>
              {/if}
              <button class="icon-x" title="Not a match" onclick={() => app.rejectLlmMatch(own!.id)}>✕</button>
            </li>
          {/each}
        </ul>
      </Section>
    {/if}

    {#snippet propText(label: (id: string) => string, e: { source: string; target: string; data?: { label: string; direction?: string } })}
      {@const [a, b] = arrows(e.data?.direction)}
      <span>{label(e.source)} <span class="phrase">{a} {e.data?.label || '…'} {b}</span> {label(e.target)}</span>
    {/snippet}

    <Section title="Missing from my map" count={r.missingNodes.length + missingEdges.length}>
      {#snippet info()}
        <p>Concepts and links of the reference that your map does not have yet. Click one to see where it would go.</p>
        <p><b>Show on map</b> adds all of them as dashed suggestions that you can accept (✓) or dismiss (✕).</p>
      {/snippet}
      {#snippet aside()}
        {#if r.missingNodes.length || missingEdges.length}
          <button class="btn small" title={app.showingMissing ? 'Bring back dismissed suggestions' : 'Show everything missing as dashed suggestions'} onclick={() => app.showMissing()}>{app.showingMissing ? 'Reset' : 'Show on map'}</button>
        {/if}
      {/snippet}
      {#if r.missingNodes.length || missingEdges.length}
        {#if r.missingNodes.length}
          <h4 class="cmp-sub">Concepts</h4>
          <ul class="cmp-list">
            {#each r.missingNodes as id (id)}
              <li class="missing"><button class="cmp-item" title="Show on map" onclick={() => app.focusReference('node', id)}><i class="dot"></i><span>{refLabel(id)}</span></button></li>
            {/each}
          </ul>
        {/if}
        {#if missingEdges.length}
          <h4 class="cmp-sub">Links</h4>
          <ul class="cmp-list">
            {#each missingEdges as e (e.id)}
              <li class="missing"><button class="cmp-item" title="Show on map" onclick={() => app.focusReference('edge', e.id)}><i class="dot"></i>{@render propText(refLabel, e)}</button></li>
            {/each}
          </ul>
        {/if}
      {:else}
        <p class="cmp-empty">Nothing missing: your map covers the whole reference.</p>
      {/if}
    </Section>

    <Section title="Only in my map" count={extraNodes.length + extraEdges.length}>
      {#snippet info()}
        <p>Concepts and links of your map that the reference does not have. They can be valid additions, or a sign of a different wording: try <b>Allow typos</b> or <b>LLM</b> matching.</p>
      {/snippet}
      {#if extraNodes.length || extraEdges.length}
        {#if extraNodes.length}
          <h4 class="cmp-sub">Concepts</h4>
          <ul class="cmp-list">
            {#each extraNodes as n (n.id)}
              <li class="extra"><button class="cmp-item" title="Show on map" onclick={() => app.focusElement(n.id)}><i class="dot"></i><span>{nodeText(n.data)}</span></button></li>
            {/each}
          </ul>
        {/if}
        {#if extraEdges.length}
          <h4 class="cmp-sub">Links</h4>
          <ul class="cmp-list">
            {#each extraEdges as e (e.id)}
              <li class="extra"><button class="cmp-item" title="Show on map" onclick={() => app.focusElement(e.id)}><i class="dot"></i>{@render propText(ownLabel, e)}</button></li>
            {/each}
          </ul>
        {/if}
      {:else}
        <p class="cmp-empty">Everything in your map also appears in the reference.</p>
      {/if}
    </Section>
  {/if}
</div>
