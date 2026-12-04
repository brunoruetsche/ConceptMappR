// Minimal Markdown renderer for assistant messages: paragraphs, line breaks,
// headings, bullet/numbered lists, **bold**, *italic* and `code`.
// All text is HTML-escaped first, so model output can never inject markup.
// Concept names the model mentions ("Label" or **Label**) become buttons
// (class "concept-ref", data-id) that the chat turns into links to the map.

const esc = (s: string) => s.replace(/&/g, '&amp;').replace(/</g, '&lt;').replace(/>/g, '&gt;').replace(/"/g, '&quot;');
const reEsc = (s: string) => s.replace(/[.*+?^${}()|[\]\\]/g, '\\$&');

export type Concept = { id: string; label: string };

export function renderMarkdown(md: string, concepts: Concept[] = []): string {
  // Concept links: longest labels first so "Climate Change Policy" wins over "Climate Change".
  const byLabel = new Map<string, string>();
  for (const c of concepts) {
    const l = c.label.trim();
    if (l && !byLabel.has(l.toLowerCase())) byLabel.set(l.toLowerCase(), c.id);
  }
  const labels = [...byLabel.keys()].sort((a, b) => b.length - a.length).map((l) => reEsc(esc(l)));
  const alt = labels.join('|');
  const quoted = alt ? new RegExp(`(&quot;|“|‘|')(${alt})([.,;:!?]?)(&quot;|”|’|')`, 'gi') : null;
  const bold = alt ? new RegExp(`<strong>(${alt})</strong>`, 'gi') : null;
  const idOf = (text: string) =>
    byLabel.get(text.toLowerCase().replace(/&amp;/g, '&').replace(/&lt;/g, '<').replace(/&gt;/g, '>').replace(/&quot;/g, '"'));
  const ref = (text: string) => {
    const id = idOf(text);
    return id ? `<button type="button" class="concept-ref" data-id="${esc(id)}">${text}</button>` : text;
  };

  const inline = (raw: string) => {
    let s = esc(raw);
    s = s.replace(/`([^`]+)`/g, '<code>$1</code>');
    s = s.replace(/\*\*([^*]+)\*\*|__([^_]+)__/g, (_, a, b) => `<strong>${a ?? b}</strong>`);
    s = s.replace(/(^|[^*\w])\*(?!\s)([^*]+?)\*(?!\w)/g, '$1<em>$2</em>');
    if (bold) s = s.replace(bold, (_, l) => `<strong>${ref(l)}</strong>`);
    // Linked names drop their quotes; the link style marks them already.
    if (quoted) s = s.replace(quoted, (m, _o, l, p) => (idOf(l) ? `${ref(l)}${p}` : m));
    return s;
  };

  const out: string[] = [];
  let list: 'ul' | 'ol' | null = null;
  let para: string[] = [];
  const flushPara = () => {
    if (para.length) out.push(`<p>${para.join('<br>')}</p>`);
    para = [];
  };
  const closeList = () => {
    if (list) out.push(`</${list}>`);
    list = null;
  };
  const openList = (kind: 'ul' | 'ol') => {
    flushPara();
    if (list !== kind) {
      closeList();
      out.push(`<${kind}>`);
      list = kind;
    }
  };

  for (const line of md.replace(/\r/g, '').split('\n')) {
    let m: RegExpMatchArray | null;
    if (!line.trim()) {
      flushPara();
      closeList();
    } else if ((m = line.match(/^\s*#{1,6}\s+(.*)$/))) {
      flushPara();
      closeList();
      out.push(`<p class="md-h">${inline(m[1])}</p>`);
    } else if ((m = line.match(/^(\s*)[-*•]\s+(.*)$/))) {
      openList('ul');
      out.push(`<li${m[1].length >= 2 ? ' class="sub"' : ''}>${inline(m[2])}</li>`);
    } else if ((m = line.match(/^(\s*)\d+[.)]\s+(.*)$/))) {
      openList('ol');
      out.push(`<li${m[1].length >= 2 ? ' class="sub"' : ''}>${inline(m[2])}</li>`);
    } else if (list && /^\s{2,}\S/.test(line)) {
      // continuation of the previous list item
      out[out.length - 1] = out[out.length - 1].replace(/<\/li>$/, ` ${inline(line.trim())}</li>`);
    } else if (/^\s*([-*_])\s*\1\s*\1[\s\-*_]*$/.test(line)) {
      flushPara();
      closeList();
    } else {
      closeList();
      para.push(inline(line.trim()));
    }
  }
  flushPara();
  closeList();
  return out.join('');
}
