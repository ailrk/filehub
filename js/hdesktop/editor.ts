/*
 * The built-in text editor: a plugin window, written against the same plugin
 * API as any other plugin (pluginUI.ts).
 *
 *   win.state('file')   which file: { targetId, path, name }
 *   win.text('body')    the text, a shared CRDT text (workspace/text.ts): the
 *                       window is synced, so the same file can be edited in
 *                       several tabs or devices at once without overwriting
 *   win.state('saved')  a hash of what's on disk, to show "Unsaved changes"
 *
 * Only the window that opens the file reads it from the server. A copy of the
 * window in another tab, or the same window after a reload, already has the
 * text in the workspace doc; reading it again there would insert it twice.
 */

import { createPluginUI } from './pluginUI.js';
import type { PluginWindow, SharedText, SharedValue } from './pluginUI.js';
import type { WindowOptions } from '../widget.js';
import { i18n } from '../i18n.js';
import * as Balloon from '../widget.js';

export const EDITOR_PLUGIN = '__editor__';

export interface EditorFile {
  targetId: string;
  /** The client path, percent encoded (as in data-path). */
  path: string;
  name: string;
}

/** Larger files are left to download: the whole text is re-read on every keystroke. */
const MAX_BYTES = 1024 * 1024;

/** Open a file in a new editor window. */
export function open(file: EditorFile): void {
  run(createPluginUI(EDITOR_PLUGIN).window({ title: file.name, width: 720, height: 520 }), file);
}

/** Bring back an editor window described by the workspace doc. */
export function reopen(defaults: WindowOptions): void {
  run(createPluginUI(EDITOR_PLUGIN, defaults).window(), null);
}

function run(win: PluginWindow, opening: EditorFile | null): void {
  const t = i18n();
  const location = win.state<EditorFile | null>('file', null);
  if (opening) location.set(opening);
  const file = location.get();
  if (!file) { win.close(); return; }

  const text  = win.text('body');
  const saved = win.state<string>('saved', '');

  win.body.classList.add('editor');
  win.body.innerHTML = `
    <div class="editor-bar">
      <span class="editor-status"></span>
      <button class="btn btn-accent editor-save" type="button"></button>
    </div>
    <textarea class="editor-text" spellcheck="false" wrap="off"></textarea>`;
  const status   = win.body.querySelector<HTMLElement>('.editor-status')!;
  const saveBtn  = win.body.querySelector<HTMLButtonElement>('.editor-save')!;
  const textarea = win.body.querySelector<HTMLTextAreaElement>('.editor-text')!;
  saveBtn.textContent = t.editor_save;
  saveBtn.hidden = t.readOnly;
  textarea.readOnly = t.readOnly;

  const showStatus = () => {
    const unsaved = hash(text.get()) !== saved.get();
    status.textContent = unsaved ? t.editor_unsaved : t.editor_saved;
    status.classList.toggle('unsaved', unsaved);
  };

  const save = async () => {
    if (t.readOnly) return;
    const content = text.get();
    const res = await fetch('/files/update', {
      method: 'POST',
      headers: { 'X-NoodleOS-TargetId': file.targetId },
      body: new URLSearchParams({ path: file.path, content }),
    });
    if (res.ok) saved.set(hash(content));
    else Balloon.pushBalloon({ kind: 'ErrorMsg', msg: (await res.text()) || `${res.status}`, duration: 4000 });
    showStatus();
  };

  textarea.value = text.get();
  textarea.addEventListener('input', () => { text.set(textarea.value); showStatus(); });
  textarea.addEventListener('keydown', e => {
    if ((e.ctrlKey || e.metaKey) && e.key === 's') { e.preventDefault(); void save(); }
    else if (e.key === 'Tab' && !e.shiftKey && !textarea.readOnly) {
      e.preventDefault();
      textarea.setRangeText('\t', textarea.selectionStart, textarea.selectionEnd, 'end');
      text.set(textarea.value);
      showStatus();
    }
  });
  saveBtn.addEventListener('click', () => void save());

  // Someone else typed: take their text, keep our caret where it was.
  text.subscribe((value, moveIndex) => {
    const [start, end] = [moveIndex(textarea.selectionStart), moveIndex(textarea.selectionEnd)];
    textarea.value = value;
    if (document.activeElement === textarea) textarea.setSelectionRange(start, end);
    showStatus();
  });
  saved.subscribe(showStatus);

  win.show();
  showStatus();
  if (opening) {
    void load(file, text, saved).then(ok => {
      if (!ok) { win.close(); Balloon.pushBalloon({ kind: 'ErrorMsg', msg: t.editor_not_text, duration: 4000 }); return; }
      textarea.value = text.get();
      showStatus();
      textarea.focus();
    });
  }
}

/** Read the file from the server into the shared text. False if it isn't text. */
async function load(file: EditorFile, text: SharedText, saved: SharedValue<string>): Promise<boolean> {
  const res = await fetch(`/serve?file=${encodeURIComponent(file.path)}&target=${encodeURIComponent(file.targetId)}`);
  const bytes = new Uint8Array(await res.arrayBuffer());
  if (!res.ok || bytes.length > MAX_BYTES || bytes.includes(0)) return false;
  const content = new TextDecoder().decode(bytes);
  text.set(content);
  saved.set(hash(content));
  return true;
}

/** FNV-1a: enough to tell whether the text still matches what was saved. */
function hash(s: string): string {
  let h = 0x811c9dc5;
  for (let i = 0; i < s.length; i++) h = Math.imul(h ^ s.charCodeAt(i), 0x01000193);
  return (h >>> 0).toString(16) + ':' + s.length;
}
