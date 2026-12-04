<!-- A suggested concept (from Compare or the assistant) to accept or dismiss. -->
<script lang="ts">
  import { Handle, Position, type NodeProps } from '@xyflow/svelte';
  import { app, type GhostNode } from './state.svelte';

  let { id, data, selected }: NodeProps<GhostNode> = $props();
  import { t } from './i18n.svelte';
</script>

<div class={['concept', 'ghost', `origin-${data.origin}`, { selected }]} title={data.rationale}>
  <div class="concept-label">{data.label}</div>
  <div class="ghost-actions nodrag">
    <button title={t('Add to my map')} onclick={() => app.acceptGhost(id)}>✓</button>
    <button title={t('Dismiss')} onclick={() => app.rejectGhost(id)}>✕</button>
  </div>
  <Handle type="source" position={Position.Top} class="handle hidden" isConnectable={false} />
</div>
