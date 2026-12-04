<!-- The app's mark: a tiny concept map (three linked concepts), drawn in the accent colour. -->
<script lang="ts">
  let { size = 28 }: { size?: number } = $props();
</script>

<svg class="mark" width={size} height={size} viewBox="0 0 32 32" aria-hidden="true">
  <path d="M9 10 L23 8 M9 10 L16 24 M23 8 L16 24" stroke="currentColor" stroke-width="2" stroke-linecap="round" fill="none" opacity="0.45" />
  <circle cx="9" cy="10" r="5" fill="currentColor" />
  <circle cx="23" cy="8" r="4" fill="currentColor" opacity="0.75" />
  <circle cx="16" cy="24" r="5.5" fill="currentColor" opacity="0.9" />
</svg>
