<!--
  Small line icons for menus. Shapes from Lucide (https://lucide.dev, ISC license),
  drawn in the current text color.
-->
<script lang="ts">
  let { name, size = 16, weight = 2 }: { weight?: number; name: 'check' | 'approx' | 'unequal' | 'send' | 'image' | 'vector' | 'chart' | 'table' | 'file' | 'braces' | 'network' | 'archive' | 'panel' | 'trash' | 'select' | 'layout' | 'view' | 'export'; size?: number } = $props();
</script>

<svg class="icon" width={size} height={size} viewBox="0 0 24 24" fill="none" stroke="currentColor" stroke-width={weight} stroke-linecap="round" stroke-linejoin="round" aria-hidden="true">
  {#if name === 'check'}
    <path d="M5 12.5 10 17.5 19 7" />
  {:else if name === 'approx'}
    <path d="M5 9.5c2.3-2 4.7-2 7 0s4.7 2 7 0" /><path d="M5 15.5c2.3-2 4.7-2 7 0s4.7 2 7 0" />
  {:else if name === 'unequal'}
    <path d="M5 9h14" /><path d="M5 15h14" /><path d="M15 4 9 20" />
  {:else if name === 'send'}
    <path d="m22 2-7 20-4-9-9-4Z" /><path d="M22 2 11 13" />
  {:else if name === 'image'}
    <rect x="3" y="3" width="18" height="18" rx="2" /><circle cx="9" cy="9" r="2" /><path d="m21 15-3.1-3.1a2 2 0 0 0-2.8 0L6 21" />
  {:else if name === 'vector'}
    <path d="M12 19 19 12l3 3-7 7-3-3Z" /><path d="m18 13-1.5-7.5L2 2l3.5 14.5L13 18l5-5Z" /><path d="m2 2 7.6 7.6" /><circle cx="11" cy="11" r="2" />
  {:else if name === 'chart'}
    <path d="M3 3v18h18" /><path d="M18 17V9" /><path d="M13 17V5" /><path d="M8 17v-3" />
  {:else if name === 'table'}
    <rect x="3" y="3" width="18" height="18" rx="2" /><path d="M3 9h18" /><path d="M3 15h18" /><path d="M9 3v18" />
  {:else if name === 'file'}
    <path d="M15 2H6a2 2 0 0 0-2 2v16a2 2 0 0 0 2 2h12a2 2 0 0 0 2-2V7Z" /><path d="M14 2v4a2 2 0 0 0 2 2h4" /><path d="M16 13H8" /><path d="M16 17H8" />
  {:else if name === 'braces'}
    <path d="M8 3H7a2 2 0 0 0-2 2v5a2 2 0 0 1-2 2 2 2 0 0 1 2 2v5c0 1.1.9 2 2 2h1" /><path d="M16 21h1a2 2 0 0 0 2-2v-5c0-1.1.9-2 2-2a2 2 0 0 1-2-2V5a2 2 0 0 0-2-2h-1" />
  {:else if name === 'network'}
    <circle cx="12" cy="5" r="3" /><circle cx="5" cy="19" r="3" /><circle cx="19" cy="19" r="3" /><path d="m10.4 7.6-3.8 8.8" /><path d="m13.6 7.6 3.8 8.8" /><path d="M8 19h8" />
  {:else if name === 'archive'}
    <rect x="2" y="3" width="20" height="5" rx="1" /><path d="M4 8v11a2 2 0 0 0 2 2h12a2 2 0 0 0 2-2V8" /><path d="M10 12h4" />
  {:else if name === 'panel'}
    <rect x="3" y="3" width="18" height="18" rx="2" /><path d="M15 3v18" />
  {:else if name === 'layout'}
    <rect x="3" y="3" width="8" height="8" rx="2" /><path d="M7 11v4a2 2 0 0 0 2 2h4" /><rect x="13" y="13" width="8" height="8" rx="2" />
  {:else if name === 'view'}
    <path d="M2.06 12.35a1 1 0 0 1 0-.7 10.75 10.75 0 0 1 19.88 0 1 1 0 0 1 0 .7 10.75 10.75 0 0 1-19.88 0" /><circle cx="12" cy="12" r="3" />
  {:else if name === 'export'}
    <path d="M12 15V3" /><path d="M21 15v4a2 2 0 0 1-2 2H5a2 2 0 0 1-2-2v-4" /><path d="m7 10 5 5 5-5" />
  {:else if name === 'trash'}
    <path d="M3 6h18" /><path d="M19 6v14c0 1-1 2-2 2H7c-1 0-2-1-2-2V6" /><path d="M8 6V4c0-1 1-2 2-2h4c1 0 2 1 2 2v2" /><path d="M10 11v6" /><path d="M14 11v6" />
  {:else if name === 'select'}
    <path d="M12.03 12.68a.5.5 0 0 1 .65-.65l9 3.5a.5.5 0 0 1-.03.94l-3.45 1.07a1 1 0 0 0-.66.66l-1.07 3.44a.5.5 0 0 1-.94.03z" /><path d="M5 3a2 2 0 0 0-2 2" /><path d="M19 3a2 2 0 0 1 2 2" /><path d="M5 21a2 2 0 0 1-2-2" /><path d="M9 3h1" /><path d="M9 21h2" /><path d="M14 3h1" /><path d="M3 9v1" /><path d="M21 9v2" /><path d="M3 14v1" />
  {/if}
</svg>
