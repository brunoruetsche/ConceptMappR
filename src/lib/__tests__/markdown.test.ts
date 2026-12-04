import { describe, expect, it } from 'vitest';
import { renderMarkdown } from '../markdown';

describe('renderMarkdown', () => {
  it('renders lists, bold, italics and paragraphs', () => {
    const html = renderMarkdown('- **Structure**: good\n- *Links*: few\n\nNext paragraph\nsecond line');
    expect(html).toBe('<ul><li><strong>Structure</strong>: good</li><li><em>Links</em>: few</li></ul><p>Next paragraph<br>second line</p>');
  });
  it('numbered lists and headings', () => {
    expect(renderMarkdown('### Tips\n1. One\n2) Two')).toBe('<p class="md-h">Tips</p><ol><li>One</li><li>Two</li></ol>');
  });
  it('escapes HTML from the model', () => {
    const html = renderMarkdown('<img src=x onerror=alert(1)> **<b>x</b>**');
    expect(html).not.toContain('<img');
    expect(html).not.toContain('<b>');
    expect(html).toContain('&lt;img');
  });
  it('turns quoted and bold concept names into links', () => {
    const html = renderMarkdown('Link "Global Warming" and **Water Shortage**, not "Mars". See "Global Warming."', [
      { id: 'n1', label: 'Global Warming' },
      { id: 'n2', label: 'Water Shortage' },
    ]);
    expect(html).toContain('Link <button type="button" class="concept-ref" data-id="n1">Global Warming</button> and');
    expect(html).toContain('See <button type="button" class="concept-ref" data-id="n1">Global Warming</button>.');
    expect(html).toContain('<strong><button type="button" class="concept-ref" data-id="n2">Water Shortage</button></strong>');
    expect(html).toContain('&quot;Mars&quot;');
  });
  it('does not treat multiplication-like stars as italics', () => {
    expect(renderMarkdown('2 * 3 * 4')).toBe('<p>2 * 3 * 4</p>');
  });
});
