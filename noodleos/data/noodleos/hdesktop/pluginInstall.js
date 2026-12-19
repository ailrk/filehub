/*
 * Settings → Plugins: install plugins by dropping their files on the tab (the
 * dashed box says so, and lights up; anywhere on the tab will do), or by
 * clicking the box to choose them. A file is tried first: it must be JavaScript that runs and
 * registers at least one usable plugin, or it's refused with the reason. One
 * that passes is added like code typed into "Add plugin", under the file's
 * name (the server's form: NoodleOS.Server.Settings).
 */
import { tr } from '../i18n.js';
import * as PluginLog from '../pluginLog.js';
import { esc } from '../widget.js';
const ZONE = '[data-plugin-drop]';
/** The server's limit for a plugin's code. */
const MOST_BYTES = 1_000_000;
/** Registered once on document: the tab is drawn again after every change. */
export function register() {
    // Before the file browser's own handlers (drag.ts), which would upload the file.
    document.addEventListener('dragover', e => { if (zoneOf(e)) {
        e.preventDefault();
        e.stopPropagation();
        mark(e, true);
    } }, true);
    // Left for good, not for one of its own children.
    document.addEventListener('dragleave', e => { if (!zoneOf(e)?.contains(e.relatedTarget))
        mark(e, false); }, true);
    document.addEventListener('drop', e => {
        if (!zoneOf(e))
            return;
        e.preventDefault();
        e.stopPropagation();
        mark(e, false);
        void install([...(e.dataTransfer?.files ?? [])]);
    }, true);
    document.addEventListener('change', e => {
        const input = e.target;
        if (!input.matches?.('.plugin-drop input[type=file]'))
            return;
        void install([...(input.files ?? [])]);
        input.value = '';
    });
}
const zoneOf = (e) => e.target?.closest?.(ZONE) ?? null;
const mark = (e, over) => zoneOf(e)?.classList.toggle('is-over', over);
/** Why this code isn't a plugin, or null if it is. It's run, once, to see what it registers. */
export function problemWith(source) {
    const fh = window.noodleos;
    if (!fh)
        return tr('Plugins are not available on this page.');
    const registered = [];
    const real = fh.registerPlugin;
    fh.registerPlugin = def => { registered.push(def); };
    try {
        new Function(source)();
    }
    catch (e) {
        return tr("it doesn't run: {why}", { why: e instanceof Error ? `${e.name}: ${e.message}` : String(e) });
    }
    finally {
        fh.registerPlugin = real;
    }
    if (registered.length === 0)
        return tr('it registers no plugin (it never calls window.noodleos.registerPlugin)');
    return registered.map(PluginLog.checkDef).find(Boolean) ?? null;
}
async function install(files) {
    const results = [];
    for (const file of files)
        results.push({ name: file.name, problem: await installOne(file) });
    const out = document.getElementById('plugin-drop-result');
    if (out)
        out.innerHTML = results.map(r => r.problem
            ? `<div class="plugin-drop-line is-refused"><i class="bx bx-error-circle"></i>${esc(r.name)}: ${esc(r.problem)}</div>`
            : `<div class="plugin-drop-line"><i class="bx bx-check-circle"></i>${tr('{name} installed', { name: esc(r.name) })}</div>`).join('');
}
/** Try one file and add it; the reason if it wasn't. */
async function installOne(file) {
    if (!/\.m?js$/i.test(file.name))
        return tr('not a JavaScript file (.js)');
    if (file.size > MOST_BYTES)
        return tr('too long for a plugin (1 MB at most)');
    const source = await file.text();
    const problem = problemWith(source);
    if (problem)
        return problem;
    // The server answers with the add form: empty when it took the plugin, or
    // as sent with why it didn't (a name that's taken).
    await htmx.ajax('POST', '/settings/js-plugins', {
        target: '#plugin-add-form', swap: 'outerHTML',
        values: { name: file.name.replace(/\.m?js$/i, ''), source },
    });
    const refused = document.querySelector('#plugin-add-form .plugin-editor-error')?.textContent?.trim();
    if (!refused)
        return null;
    // Shown with the form too, where the name can be changed.
    const toggle = document.querySelector('#plugin-add-toggle');
    if (toggle)
        toggle.checked = true;
    return refused;
}
