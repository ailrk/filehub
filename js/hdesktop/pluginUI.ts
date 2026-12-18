/*
 * The `ui` object handed to JS plugins.
 *
 * Synced state
 * ------------
 * A plugin's window can keep state that persists across reloads and is synced
 * across tabs and devices (a CRDT: see workspace/doc.ts):
 *
 *   const win = ui.window({ title: 'Grep' });
 *   const pattern = win.state('pattern', '');    // key, value until first set
 *   input.value = pattern.get();
 *   input.oninput = () => pattern.set(input.value);
 *   pattern.subscribe(v => { input.value = v; }); // changes from other tabs/devices
 *
 * Each key is its own last-writer-wins value: two tabs setting different keys at
 * the same time both win; for one key the later set wins. Store a whole object
 * under one key when its parts must change together. Values must be JSON.
 * `subscribe` is not called for the window's own `set`s.
 *
 * For text that several people may edit at once, use `win.text(key)` instead:
 * concurrent edits merge character by character (a Fugue CRDT: see
 * workspace/text.ts) rather than the later one replacing the other.
 *
 *   const text = win.text('body');
 *   ta.value = text.get();
 *   ta.oninput = () => text.set(ta.value);        // records only what changed
 *   text.subscribe((v, move) => {                 // keep the caret in place
 *     const [s, e] = [move(ta.selectionStart), move(ta.selectionEnd)];
 *     ta.value = v;
 *     ta.setSelectionRange(s, e);
 *   });
 *
 * State and text are synced only for windows the workspace can reopen (node
 * plugins); for other windows they stay in this tab, with the same API.
 *
 * Synced state must be self-contained: it must say everything needed to show
 * it in any tab or device, without relying on what that tab has on screen
 * (its current target, folder or file list). E.g. the viewer stores
 * { targetId, path, mime } and loads the file from that alone; the file list
 * on screen only adds extras (prev/next) when it happens to match.
 */

import * as Balloon from '../widget.js';
import * as Workspace from './workspace.js';
import * as Client from '../client.js';
import * as PluginLog from '../pluginLog.js';
import type { WindowHandle, WindowOptions } from '../widget.js';
export type { WindowHandle } from '../widget.js';
export type { SharedValue, SharedText } from './workspace.js';

declare var htmx: any;

/** A plugin's window: a WindowHandle plus its synced state and texts. */
export interface PluginWindow extends WindowHandle {
  state<T>(key: string, initial: T): Workspace.SharedValue<T>;
  text(key: string): Workspace.SharedText;
}

export interface PluginUI {
  window(opts?: { title?: string; width?: number; height?: number }): PluginWindow;
  notify(msg: string, kind?: 'info' | 'error'): void;
  fetch(path: string, opts?: RequestInit): Promise<Response>;
  selectedFiles(): string[];
  refresh(): void;
}

/**
 * `windowDefaults` override what the plugin asks for; used to reopen a synced
 * window with its saved id, title and geometry.
 */
export function createPluginUI(pluginName: string, windowDefaults: WindowOptions = {}): PluginUI {
  return {

    window(opts = {}) {
      const handle = Workspace.openWindow(pluginName, { ...opts, ...windowDefaults });
      return Object.assign(handle, {
        state: <T>(key: string, initial: T) => Workspace.windowState(handle.id, key, initial),
        text: (key: string) => Workspace.windowText(handle.id, key),
      });
    },

    notify(msg, kind = 'info') {
      if (kind === 'error') PluginLog.note({ phase: 'said', plugin: pluginName, message: msg });
      Balloon.pushBalloon({
        kind: kind === 'error' ? 'ErrorMsg' : 'InfoMsg',
        msg,
        duration: 3000,
      });
    },

    // What comes back is the plugin's to deal with; a request that failed is noted too.
    async fetch(path, opts = {}) {
      const asked = `${opts.method ?? 'GET'} ${path}`;
      try {
        const res = await Client.noodleosFetch(path, opts);
        if (!res.ok) PluginLog.note({ phase: 'request', plugin: pluginName, message: `${asked} answered ${res.status}` });
        return res;
      } catch (e) {
        PluginLog.note({ phase: 'request', plugin: pluginName, message: `${asked} didn't go through: ${e instanceof Error ? e.message : String(e)}` });
        throw e;
      }
    },

    selectedFiles() {
      return Array.from(
        document.querySelectorAll<HTMLElement>('#table .table-item.selected[data-path]')
      ).map(el => el.dataset.path!);
    },

    refresh() {
      htmx.ajax('GET', '/', { target: '#index', swap: 'none' });
    },

  };
}
