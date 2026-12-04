<script lang="ts" generics="T extends string">
  import type { Snippet } from 'svelte';
  let {
    options,
    value,
    onchange,
    item,
  }: {
    options: { value: T; label?: string; title?: string }[];
    value?: T;
    onchange: (v: T) => void;
    item?: Snippet<[T]>;
  } = $props();
</script>

<div class="segmented">
  {#each options as o (o.value)}
    <button class:active={value === o.value} title={o.title} onclick={() => onchange(o.value)}>
      {#if item}{@render item(o.value)}{:else}{o.label}{/if}
    </button>
  {/each}
</div>
