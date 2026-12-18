/*
 * JavaScript with its syntax coloured, in a plain textarea.
 *
 * The textarea stays what's typed in, and what a form submits. Under it lies a
 * <pre> of the same size and font showing the same text, coloured; the
 * textarea's own text is transparent, so only its caret and selection show.
 * No editor library: this is all there is to it.
 */

import { esc } from './widget.js';

const KEYWORDS = 'async await break case catch class const continue default delete do else export extends finally for from function if import in instanceof let new of return static super switch this throw try typeof var void while yield';
const LITERALS = 'true false null undefined NaN Infinity';

// One alternative per kind of token, in the order they're tried.
const TOKENS: [kind: string, pattern: string][] = [
  ['comment', String.raw`\/\/[^\n]*|\/\*[\s\S]*?(?:\*\/|$)`],
  ['string',  '`(?:\\\\[\\s\\S]|[^`\\\\])*(?:`|$)|\'(?:\\\\.|[^\'\\\\\\n])*\'?|"(?:\\\\.|[^"\\\\\\n])*"?'],
  ['number',  String.raw`\b(?:0x[\da-f]+|\d[\d_]*(?:\.\d+)?(?:e[+-]?\d+)?)\b`],
  ['keyword', String.raw`\b(?:${KEYWORDS.split(' ').join('|')})\b`],
  ['literal', String.raw`\b(?:${LITERALS.split(' ').join('|')})\b`],
  ['call',    String.raw`[A-Za-z_$][\w$]*(?=\s*\()`],
];
const TOKEN = new RegExp(TOKENS.map(([, p]) => `(${p})`).join('|'), 'gi');

/** The code as HTML: its tokens in spans (`tok-comment`, `tok-string`, …). */
export function highlight(source: string): string {
  let html = '';
  let at = 0;
  for (const m of source.matchAll(TOKEN)) {
    const kind = TOKENS[m.slice(1).findIndex(g => g !== undefined)][0];
    html += esc(source.slice(at, m.index)) + `<span class="tok-${kind}">${esc(m[0])}</span>`;
    at = m.index + m[0].length;
  }
  return html + esc(source.slice(at));
}

/** Colour a textarea's code as it's typed. Safe to call again on the same one. */
export function enhance(area: HTMLTextAreaElement): void {
  if (area.parentElement?.classList.contains('code-editor')) return;
  const box = document.createElement('div');
  box.className = 'code-editor';
  const shown = document.createElement('pre');
  shown.className = 'code-highlight';
  shown.setAttribute('aria-hidden', 'true');
  area.replaceWith(box);
  box.append(shown, area);

  const draw = () => {
    // A last empty line has no height in a <pre> unless something follows it.
    shown.innerHTML = highlight(area.value) + '\n ';
    // Wrap where the textarea wraps: it's narrower by its scrollbar, when it has one.
    shown.style.paddingRight = `${12 + area.offsetWidth - area.clientWidth - 2}px`;
    shown.scrollTop = area.scrollTop;
  };
  area.addEventListener('input', draw);
  area.addEventListener('scroll', () => { shown.scrollTop = area.scrollTop; });
  new ResizeObserver(draw).observe(area);
  draw();
}

/** Every code box on the page not coloured yet (they come and go with htmx swaps). */
export function enhanceAll(): void {
  document.querySelectorAll<HTMLTextAreaElement>('textarea.code-textarea').forEach(enhance);
}
