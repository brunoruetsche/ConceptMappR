<script lang="ts">
  import type { Snippet } from 'svelte';
  import Info from './Info.svelte';
  import { t } from '../i18n.svelte';

  let {
    title,
    count,
    info,
    children,
    aside,
  }: { title: string; count?: number; info?: Snippet; children?: Snippet; aside?: Snippet } = $props();
</script>

<section class="section">
  <header>
    <span class="section-title">
      <h3>{title}</h3>
      {#if count !== undefined}<span class="count" class:zero={count === 0}>{count}</span>{/if}
      {#if info}<Info label={t('About “{title}”', { title })}>{@render info()}</Info>{/if}
    </span>
    {@render aside?.()}
  </header>
  {@render children?.()}
</section>
