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
  const plural = (n: number, one: string, many: string) => `${n} ${n === 1 ? one : many}`;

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
    <button class="btn link-btn" onclick={() => fileInput.click()}>or import a reference file…</button>
  </Section>

  <Section title="Matching">
    <Segmented
      value={o.matching}
      onchange={(matching: MatchingType) => set({ matching })}
      options={[
        { value: 'exact', label: 'Exact', title: 'Labels must be identical' },
        { value: 'typos', label: 'Allow typos', title: 'Labels may differ by a few letters' },
        { value: 'llm', label: 'LLM', title: 'An LLM matches synonyms and paraphrases' },
      ]}
    />
    {#if o.matching === 'typos'}
      <label class="inline">
        <span class="grow">Allowed typos</span>
        <input type="range" min="1" max="5" value={o.distance} oninput={(e) => set({ distance: +e.currentTarget.value })} />
        <b class="num">{o.distance}</b>
      </label>
      <p class="hint">Applies to concepts and, if they must match, linking phrases. Swapped letters count as one typo.</p>
    {/if}
    <label class="check"><input type="checkbox" checked={o.ignoreCase} onchange={(e) => set({ ignoreCase: e.currentTarget.checked })} /> Ignore upper/lower case</label>
    <label class="check"><input type="checkbox" checked={o.edgeLabels} onchange={(e) => set({ edgeLabels: e.currentTarget.checked })} /> Linking phrases must match</label>
    <label class="check"><input type="checkbox" checked={o.direction} onchange={(e) => set({ direction: e.currentTarget.checked })} /> Direction must match</label>

    {#if o.matching === 'llm'}
      <div class="llm-box">
        <ModelPicker compact />
        <button class="btn primary" disabled={!ref || app.llmBusy} onclick={() => app.runLlmMatching()}>
          {app.llmBusy ? 'Matching…' : app.llmMatches ? 'Run LLM matching again' : 'Run LLM matching'}
        </button>
        {#if !ref}<p class="hint">Choose a reference map first.</p>{/if}
        {#if app.llmStale}<p class="hint warn">The map has changed since the last run.</p>{/if}
        {#if app.llmError}<p class="hint error">{app.llmError}</p>{/if}
        <p class="hint">Exact matches are always used; the model adds concepts and propositions with the same meaning. Review the pairs below and remove wrong ones.</p>
      </div>
    {/if}
  </Section>

  {#if r && ref}
    <Section title="Result">
      <div class="scores">
        {#each scores as [label, v] (label)}
          <div class="score">
            <div class="score-head"><span>{label}</span><b>{Math.round(v * 100)}%</b></div>
            <div class="bar"><span style:width="{v * 100}%"></span></div>
          </div>
        {/each}
      </div>
      <div class="legend">
        <span><i style:background="var(--ok)"></i> shared</span>
        <span><i style:background="var(--fuzzy)"></i> similar</span>
        <span><i style:background="var(--extra)"></i> only in my map</span>
        <span><i class="dashed"></i> missing</span>
      </div>
    </Section>

    {#if fuzzy.length}
      <Section title="Matched despite typos ({fuzzy.length})">
        {#snippet aside()}
          <button class="btn small" title="Rename all to the reference wording" onclick={() => app.adoptReference(fuzzy.map((n) => n.id))}>Adopt all</button>
        {/snippet}
        <ul class="pairs">
          {#each fuzzy as n (n.id)}
            <li>
              <span><button class="link-btn" onclick={() => app.focusElement(n.id)}>{nodeText(n.data)}</button> <span class="approx">≈</span> {refLabel(r.matchedTo[n.id])}</span>
              <span class="pair-actions">
                <button class="btn small" title="Rename to “{refLabel(r.matchedTo[n.id])}”" onclick={() => app.adoptReference([n.id])}>Adopt</button>
              </span>
            </li>
          {/each}
        </ul>
        <p class="hint">“Adopt” renames your concept to the reference wording (undo with ⌘/Ctrl Z).</p>
      </Section>
    {/if}

    {#if o.matching === 'llm' && (llmConcepts.length || llmProps.length)}
      <Section title="Matched by the LLM ({llmConcepts.length + llmProps.length})">
        {#snippet aside()}
          <button class="btn small" title="Rename all to the reference wording" onclick={() => app.adoptReference([...llmConcepts.map(([o]) => o), ...llmProps.filter(([a, b]) => a!.data!.label !== b!.data.label).map(([a]) => a!.id)])}>Adopt all</button>
        {/snippet}
        <ul class="pairs">
          {#each llmConcepts as [own, rid] (own)}
            <li>
              <span>
                <button class="link-btn" onclick={() => app.focusElement(own)}>{ownLabel(own)}</button>
                <span class="approx">≈</span> {refLabel(rid)}
                {#if app.llmMatches?.notes[own]}<small class="muted">{app.llmMatches.notes[own]}</small>{/if}
              </span>
              <span class="pair-actions">
                <button class="btn small" title="Rename to “{refLabel(rid)}”" onclick={() => app.adoptReference([own])}>Adopt</button>
                <button class="icon-x" title="Not a match" onclick={() => app.rejectLlmMatch(own)}>✕</button>
              </span>
            </li>
          {/each}
          {#each llmProps as [own, rp] (own!.id)}
            <li class="prop">
              <span>
                <button class="link-btn" onclick={() => app.focusElement(own!.id)}>{prop(ownLabel, own!)}</button>
                <span class="approx">≈</span> {prop(refLabel, rp!)}
              </span>
              <span class="pair-actions">
                {#if own!.data!.label !== rp!.data.label}
                  <button class="btn small" title="Use the linking phrase “{rp!.data.label}”" onclick={() => app.adoptReference([own!.id])}>Adopt</button>
                {/if}
                <button class="icon-x" title="Not a match" onclick={() => app.rejectLlmMatch(own!.id)}>✕</button>
              </span>
            </li>
          {/each}
        </ul>
      </Section>
    {/if}

    <Section title="Missing ({plural(r.missingNodes.length, 'concept', 'concepts')}, {plural(missingEdges.length, 'link', 'links')})">
      {#snippet aside()}
        {#if r.missingNodes.length || missingEdges.length}
          <button class="btn small" onclick={() => app.showMissing()}>{app.showingMissing ? 'Reset suggestions' : 'Show on map'}</button>
        {/if}
      {/snippet}
      <ul class="plain">
        {#each r.missingNodes as id (id)}
          <li class="missing">
            <button class="ref-link" title="Show on map" onclick={() => app.focusReference('node', id)}>{refLabel(id)}</button>
          </li>
        {/each}
        {#each missingEdges as e (e.id)}
          {@const [a, b] = arrows(e.data.direction)}
          <li class="missing prop">
            <button class="ref-link" title="Show on map" onclick={() => app.focusReference('node', e.source)}>{refLabel(e.source)}</button>
            <button class="ref-link phrase" title="Show this link on map" onclick={() => app.focusReference('edge', e.id)}>
              <span class="dir">{a}</span> <em>{e.data.label || '(no phrase)'}</em> <span class="dir">{b}</span>
            </button>
            <button class="ref-link" title="Show on map" onclick={() => app.focusReference('node', e.target)}>{refLabel(e.target)}</button>
          </li>
        {/each}
      </ul>
      <p class="hint">Click a concept or link to see it on the map.</p>
    </Section>
    <Section title="Only in my map">
      <ul class="plain">
        {#each app.concepts.filter((n) => r.nodeStatus[n.id] === 'extra') as n (n.id)}
          <li><button class="link-btn" onclick={() => app.focusElement(n.id)}>{nodeText(n.data)}</button></li>
        {/each}
      </ul>
    </Section>
  {/if}
</div>
