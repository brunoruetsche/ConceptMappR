<script lang="ts">
  let { colors, value, onchange }: { colors: string[]; value?: string; onchange: (c: string) => void } = $props();
  import { t } from '../i18n.svelte';
</script>

<div class="swatches">
  {#each colors as c (c)}
    <button class="swatch" class:active={value === c} style:background={c} onclick={() => onchange(c)} aria-label={c}></button>
  {/each}
  <label class="swatch custom" title={t('Custom color')}>
    <input type="color" value={value ?? '#ffffff'} oninput={(e) => onchange(e.currentTarget.value)} />
  </label>
</div>
