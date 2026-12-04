<!-- Live network measures of the current map. -->
<script lang="ts">
  import { app } from '../state.svelte';
  import { nodeText } from '../model';
  import type { CentralityKey } from '../analysis';
  import Section from '../ui/Section.svelte';
  import Segmented from '../ui/Segmented.svelte';
  import { t } from '../i18n.svelte';
  import { scaleColor } from '../model';

  const fmt = (v: number) => (Number.isInteger(v) ? String(v) : v.toFixed(2));
  const m = $derived(app.measures!);
  const rows = $derived(
    app.concepts.map((n) => ({ id: n.id, label: nodeText(n.data), v: m[app.measure][n.id] ?? 0 })).sort((a, b) => b.v - a.v),
  );
  const max = $derived(Math.max(...rows.map((r) => r.v), 1e-9));
  const stats = $derived([
    [t('Concepts'), m.nodes, t('Connected concepts')],
    [t('Isolated'), m.isolates, t('Concepts without any link')],
    [t('Links'), m.edges, t('Number of propositions')],
    [t('Density'), m.density, t('Share of all possible links that exist')],
    [t('Diameter'), m.diameter, t('Longest shortest path between two concepts')],
    [t('Avg. distance'), m.meanDistance, t('Mean shortest path length between connected concepts')],
  ] as [string, number, string][]);
</script>

<div class="panel-body">
  <Section title={t('Overview')}>
    {#snippet info()}
      <p>{t('Network measures of your map. They update live while you draw. Hover over a value for its meaning.')}</p>
      <p>{t('Links are treated as undirected: their direction is not taken into account.')}</p>
    {/snippet}
    <div class="stats">
      {#each stats as [k, v, t] (k)}
        <div class="stat" title={t}><span>{k}</span><b>{fmt(v)}</b></div>
      {/each}
    </div>
  </Section>
  <Section title={t('Centrality')}>
    {#snippet info()}
      <p>{t('How central each concept is. Click a concept to see it on the map.')}</p>
      <p>{@html t('<b>Degree</b>: number of links.<br /><b>Betweenness</b>: how often it lies on the shortest path between two other concepts; high values mark bridges.<br /><b>Closeness</b>: how near it is to all other reachable concepts.')}</p>
    {/snippet}
    <Segmented
      value={app.measure}
      onchange={(v) => (app.measure = v)}
      options={[
        { value: 'degree', label: t('Degree'), title: t('Number of links of a concept') },
        { value: 'betweenness', label: t('Betweenness'), title: t('How often a concept lies on shortest paths between others') },
        { value: 'closeness', label: t('Closeness'), title: t('How close a concept is to all reachable concepts') },
      ]}
    />
    <div class="bars">
      {#each rows as r (r.id)}
        <button class="bar-row" title={t('Show on map')} onclick={() => app.focusElement(r.id)}>
          <span class="bar-label">{r.label}</span>
          <span class="bar"><span style:width="{(r.v / max) * 100}%" style:background={scaleColor(max ? r.v / max : 0).background}></span></span>
          <span class="bar-value">{fmt(r.v)}</span>
        </button>
      {/each}
    </div>
  </Section>
</div>
