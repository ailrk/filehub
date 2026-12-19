/*
 * The built-in editor for a plugin's code: the opener of 'plugin-script'
 * (pluginScripts.ts) that's there when no plugin is chosen for it. Written
 * against the plugin API, like any plugin that would take its place.
 *
 * tr("Try") runs what's typed in this page only, in place of the plugin, and opens
 * what it adds; tr("Save") makes it the plugin's code for everyone. Ctrl+S saves.
 * Code that can only be read is shown the same, without them.
 */
import { tr } from '../i18n.js';
import * as CodeEditor from '../codeEditor.js';
import { registerOpener } from './pluginUI.js';
import { KIND } from './pluginScripts.js';
export function register() {
    registerOpener(tr('Script editor'), KIND, tr('Built-in editor'), open);
}
function open(script, ui) {
    const win = ui.window({ title: `${script.readOnly ? 'Code' : 'Edit'}: ${script.name}`, width: 720, height: 560 });
    win.body.classList.add('script-editor');
    const area = document.createElement('textarea');
    area.className = 'code-textarea';
    area.spellcheck = false;
    area.value = script.source;
    area.readOnly = script.readOnly;
    const status = document.createElement('span');
    status.className = 'script-editor-status';
    const bar = document.createElement('div');
    bar.className = 'script-editor-bar';
    win.body.append(area, bar);
    CodeEditor.enhance(area);
    win.show();
    area.focus();
    if (script.readOnly) {
        status.textContent = tr('Read only: it comes from a file, or with noodleOS');
        bar.append(status);
        return;
    }
    const button = (label, icon, cls, title, act) => {
        const b = document.createElement('button');
        b.className = `btn btn-sm ${cls}`;
        b.title = title;
        b.innerHTML = `<i class="bx ${icon}"></i> ${label}`;
        b.onclick = act;
        return b;
    };
    const draw = () => {
        const changed = area.value !== script.source;
        status.textContent = `${script.hash.slice(0, 10)}${changed ? ' · changed, not saved' : ''}`;
        status.title = tr('The hash of the code as saved: {hash}', { hash: script.hash });
        save.disabled = !changed;
    };
    const doSave = async () => {
        try {
            await script.save(area.value);
            ui.notify(tr('Saved "{name}"', { name: script.name }));
        }
        catch (e) {
            ui.notify(e instanceof Error ? e.message : String(e), 'error');
        }
        draw();
    };
    const tryIt = button(tr('Try'), 'bx-play', '', tr('Run this in this page only, without saving'), () => script.run(area.value));
    const save = button(tr('Save'), 'bx-save', 'btn-accent', tr('Make this the plugin’s code, for everyone (Ctrl+S)'), () => void doSave());
    bar.append(status, tryIt, save);
    area.addEventListener('input', draw);
    area.addEventListener('keydown', e => {
        if ((e.ctrlKey || e.metaKey) && e.key === 's') {
            e.preventDefault();
            if (!save.disabled)
                void doSave();
        }
    });
    draw();
}
