<!--
  A "?" button that opens an explanation. How the app explains things:
  - Tooltip (title): one short phrase on buttons, options and values: what it is or does.
  - Info "?" (this): how something works or what it means; next to a section title.
  - Visible text: only status, warnings, empty states, and what people must know
    before acting (e.g. where data is stored or sent).
  The popover spans the nearest positioned ancestor (a section header).
-->
<script lang="ts">
  import type { Snippet } from 'svelte';
  import { t } from '../i18n.svelte';

  let { label = t('More information'), children }: { label?: string; children: Snippet } = $props();
  let open = $state(false);
  let root: HTMLElement;

  function onclick(e: MouseEvent) {
    if (open && !root.contains(e.target as Node)) open = false;
  }
</script>

<svelte:window {onclick} onkeydown={(e) => { if (e.key === 'Escape') open = false; }} />

<span class="info" bind:this={root}>
  <button type="button" class="info-btn" aria-label={label} title={label} aria-expanded={open} onclick={() => (open = !open)}>?</button>
  {#if open}
    <div class="info-pop" role="note">{@render children()}</div>
  {/if}
</span>
