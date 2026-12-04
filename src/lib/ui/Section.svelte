<script lang="ts">
  import type { Snippet } from 'svelte';
  let { title, children, aside }: { title: string; children?: Snippet; aside?: Snippet } = $props();
</script>

<section class="section">
  <header><h3>{title}</h3>{@render aside?.()}</header>
  {@render children?.()}
</section>
