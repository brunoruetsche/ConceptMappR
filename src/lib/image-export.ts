// PNG and SVG pictures of the map, drawn from the canvas without the
// interface (handles, resize controls, suggestions).

import { toPng, toSvg } from 'html-to-image';
import type { useSvelteFlow } from '@xyflow/svelte';
import type { ConceptNode } from './model';

export async function mapImage(kind: 'png' | 'svg', flow: ReturnType<typeof useSvelteFlow>, concepts: ConceptNode[], background: string): Promise<Blob> {
  const b = flow.getNodesBounds(concepts);
  const pad = 90;
  const width = Math.ceil(b.width + pad * 2);
  const height = Math.ceil(b.height + pad * 2);
  const el = document.querySelector<HTMLElement>('.svelte-flow__viewport')!;
  const opts = {
    backgroundColor: background,
    width,
    height,
    style: { width: `${width}px`, height: `${height}px`, transform: `translate(${pad - b.x}px, ${pad - b.y}px) scale(1)` },
    filter: (n: HTMLElement) => !(n.classList && ['svelte-flow__handle', 'svelte-flow__resize-control', 'ghost', 'ghost-label'].some((c) => n.classList.contains(c))),
  };
  const url = kind === 'png' ? await toPng(el, { ...opts, pixelRatio: 2 }) : await toSvg(el, opts);
  return (await fetch(url)).blob();
}
