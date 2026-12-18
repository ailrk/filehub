/*
 * Plugin problems: every way a plugin can fail, in one log.
 *
 *   load      a plugin file didn't load (syntax error, threw at top level,
 *             or the server couldn't read it). Caught by the loader the
 *             server puts in the page (pluginsDataEl), which keeps them in
 *             window.noodleos._pluginErrors until install() takes over.
 *   register  registerPlugin was given something unusable.
 *   run       the plugin threw while running: when launched (see guard), or
 *             later in its own callbacks. Plugin files are loaded with a
 *             `//# sourceURL=noodleos-plugin/<file>`, so an uncaught error or
 *             rejection whose stack names such a file is the plugin's.
 *   said      the plugin dealt with it and told the user (ui.notify(…, 'error')).
 *   request   a request it made through ui.fetch failed, or was refused.
 *
 * Each problem goes to the console and to the log in Settings → Debug
 * (Plugins tab). The first three also get a balloon; the last two don't:
 * the plugin has them in hand, and says what it wants to.
 */

import { pushBalloon } from './widget.js';

export type PluginPhase = 'load' | 'register' | 'run' | 'said' | 'request';

export interface PluginProblem {
  at: number;
  phase: PluginPhase;
  file?: string;
  plugin?: string;
  message: string;
  stack?: string;
}

type Report = Omit<PluginProblem, 'at'>;

const SOURCE_PREFIX = 'noodleos-plugin/';
const problems: PluginProblem[] = [];
const listeners = new Set<(p: PluginProblem) => void>();
let lastBalloon = { key: '', at: 0 };

export function getProblems(): readonly PluginProblem[] { return problems; }

export function onProblem(cb: (p: PluginProblem) => void): () => void {
  listeners.add(cb);
  return () => { listeners.delete(cb); };
}

/** A problem nobody dealt with: logged, and the user is told. */
export function report(r: Report & { phase: 'load' | 'register' | 'run' }): void {
  notify(note(r), r.phase);
}

/** Something that went wrong in a plugin: logged, and no more. */
export function note(r: Report): PluginProblem {
  const p: PluginProblem = { at: Date.now(), ...r };
  problems.push(p);
  if (problems.length > 200) problems.shift();
  console.error(`[plugin ${p.phase}] ${who(p)}: ${p.message}`, p.stack ?? '');
  for (const cb of listeners) cb(p);
  return p;
}

/** Run plugin code; report and swallow what it throws. */
export function guard<T>(plugin: string, f: () => T): T | undefined {
  try {
    const result = f();
    if (result instanceof Promise) result.catch(e => report({ phase: 'run', plugin, ...describe(e) }));
    return result;
  } catch (e) {
    report({ phase: 'run', plugin, ...describe(e) });
    return undefined;
  }
}

/** The problems a plugin definition has, or null if it's usable. */
export function checkDef(def: unknown): string | null {
  const d = def as JsPluginDef | null;
  if (!d || typeof d !== 'object') return 'registerPlugin needs an object';
  if (typeof d.name !== 'string' || !d.name) return 'a plugin needs a name';
  if (d.description !== undefined && typeof d.description !== 'string') return 'description must be text';
  if (d.node && typeof d.node.run !== 'function') return 'node.run must be a function';
  if (d.desktop && d.desktop.run !== undefined && typeof d.desktop.run !== 'function') return 'desktop.run must be a function';
  if (d.desktop && !d.desktop.run && !d.node) return 'desktop needs run(ui), unless the plugin is a node';
  for (const key of ['contextMenu', 'viewer', 'toolbar'] as const) {
    const entries = d[key];
    if (entries !== undefined && !Array.isArray(entries)) return `${key} must be a list`;
    for (const e of entries ?? []) if (typeof e?.mime !== 'string') return `every ${key} entry needs a mime (use "" for empty spots)`;
  }
  if (d.opens !== undefined && !Array.isArray(d.opens)) return 'opens must be a list';
  for (const o of d.opens ?? []) {
    if (typeof o?.kind !== 'string' || !o.kind) return 'every opens entry needs a kind';
    if (typeof o.run !== 'function') return 'every opens entry needs run(subject, ui)';
  }
  return null;
}

/**
 * Take over from the page's loader: report what it caught so far, report
 * directly from now on, and watch for uncaught errors from plugin files.
 */
export function install(): void {
  const fh = window.noodleos;
  if (fh) {
    fh._reportPlugin = e => report(e);
    for (const e of fh._pluginErrors?.splice(0) ?? []) report(e);
  }
  window.addEventListener('error', ev => {
    const file = pluginFileOf(ev.filename) ?? pluginFileOf((ev.error as Error | undefined)?.stack);
    if (file) report({ phase: 'run', file, ...describe(ev.error ?? ev.message) });
  });
  window.addEventListener('unhandledrejection', ev => {
    const file = pluginFileOf((ev.reason as Error | undefined)?.stack);
    if (file) report({ phase: 'run', file, ...describe(ev.reason) });
  });
}

// ---------------------------------------------------------------------------

function describe(e: unknown): { message: string; stack?: string } {
  if (e instanceof Error) return { message: `${e.name}: ${e.message}`, stack: e.stack };
  return { message: String(e) };
}

function pluginFileOf(text: string | undefined): string | undefined {
  const i = text?.indexOf(SOURCE_PREFIX) ?? -1;
  if (!text || i < 0) return undefined;
  return text.slice(i + SOURCE_PREFIX.length).match(/^[^:\s)]+/)?.[0];
}

function who(p: PluginProblem): string {
  if (p.plugin) return p.file ? `${p.plugin} (${p.file})` : p.plugin;
  return p.file ? `file ${p.file}` : 'code';
}

const VERB = { load: "didn't load", register: "couldn't register", run: 'failed' };

/** A balloon per problem, but not the same one over and over (e.g. an error every frame). */
function notify(p: PluginProblem, phase: keyof typeof VERB): void {
  const key = phase + who(p) + p.message;
  if (key === lastBalloon.key && p.at - lastBalloon.at < 10_000) return;
  lastBalloon = { key, at: p.at };
  pushBalloon({ kind: 'ErrorMsg', msg: `Plugin ${who(p)} ${VERB[phase]}: ${p.message} (details in Settings → Debug)`, duration: 8000 });
}
