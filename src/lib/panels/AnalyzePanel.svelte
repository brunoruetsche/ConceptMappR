<!-- Live network measures of the current map. -->
<script lang="ts">
  import { app } from '../state.svelte';
  import { nodeText } from '../model';
  import type { CentralityKey } from '../analysis';
  import Section from '../ui/Section.svelte';
  import Segmented from '../ui/Segmented.svelte';

  const fmt = (v: number) => (Number.isInteger(v) ? String(v) : v.toFixed(2));
  const m = $derived(app.measures!);
  const rows = $derived(
    app.concepts.map((n) => ({ id: n.id, label: nodeText(n.data), v: m[app.measure][n.id] ?? 0 })).sort((a, b) => b.v - a.v),
  );
  const max = $derived(Math.max(...rows.map((r) => r.v), 1e-9));
  const stats = $derived([
    ['Concepts', m.nodes, 'Connected concepts'],
    ['Isolated', m.isolates, 'Concepts without any link'],
    ['Links', m.edges, 'Number of propositions'],
    ['Density', m.density, 'Share of all possible links that exist'],
    ['Diameter', m.diameter, 'Longest shortest path between two concepts'],
    ['Avg. distance', m.meanDistance, 'Mean shortest path length between connected concepts'],
  ] as [string, number, string][]);
</script>

<div class="panel-body">
  <Section title="Overview">
    {#snippet info()}
      <p>Network measures of your map. They update live while you draw. Hover over a value for its meaning.</p>
      <p>Links are treated as undirected, as in the original ConceptMappR.</p>
    {/snippet}
    <div class="stats">
      {#each stats as [k, v, t] (k)}
        <div class="stat" title={t}><span>{k}</span><b>{fmt(v)}</b></div>
      {/each}
    </div>
  </Section>
  <Section title="Centrality">
    {#snippet info()}
      <p>How central each concept is. Click a concept to see it on the map.</p>
      <p><b>Degree</b>: number of links.<br /><b>Betweenness</b>: how often it lies on the shortest path between two other concepts; high values mark bridges.<br /><b>Closeness</b>: how near it is to all other reachable concepts.</p>
    {/snippet}
    <Segmented
      value={app.measure}
      onchange={(v) => (app.measure = v)}
      options={[
        { value: 'degree', label: 'Degree', title: 'Number of links of a concept' },
        { value: 'betweenness', label: 'Betweenness', title: 'How often a concept lies on shortest paths between others' },
        { value: 'closeness', label: 'Closeness', title: 'How close a concept is to all reachable concepts' },
      ]}
    />
    <div class="bars">
      {#each rows as r (r.id)}
        <button class="bar-row" onclick={() => app.focusElement(r.id)}>
          <span class="bar-label">{r.label}</span>
          <span class="bar"><span style:width="{(r.v / max) * 100}%"></span></span>
          <span class="bar-value">{fmt(r.v)}</span>
        </button>
      {/each}
    </div>
  </Section>
</div>
