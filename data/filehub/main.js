'use strict';
import * as Balloon from './widget.js';
import * as Cookie from './cookie.js';
import * as DesktopContextmenu from './hdesktop/contextmenu.js';
import * as DesktopDrag from './hdesktop/drag.js';
import * as DesktopScroll from './hdesktop/scroll.js';
import * as DesktopSelected from './hdesktop/selected.js';
import * as DesktopSort from './hdesktop/sort.js';
import * as MobileCloseSidebar from './hmobile/closeSidebar.js';
import * as MobilePanel from './hmobile/panel.js';
import * as MobileSelected from './hmobile/selected.js';
import { registerModal, esc, makeTabs } from './widget.js';
import { showNewFileModal, showNewFolderModal } from './hshared-modal.js';
import * as Home from './hdesktop/home.js';
import * as NodeGraph from './hdesktop/nodeGraph.js';
import * as Workspace from './hdesktop/workspace.js';
import Viewer, { setWindowProvider } from './viewer.js';
import { createPluginUI } from './hdesktop/pluginUI.js';
import { i18n } from './i18n.js';
import * as Client from './client.js';
import * as Debug from './debug.js';
const balloonWaitTime = 2000;
let viewer = null;
let display = Cookie.getCookie('display');
// Cookie can be stale when switching between desktop/mobile emulation in DevTools.
// Fall back to DOM: control-panel-btn only exists in the mobile template.
if (display === 'Desktop' && document.getElementById('control-panel-btn')) {
    display = 'Mobile';
}
let evtSource;
const taskLabels = new Map();
document.addEventListener('DOMContentLoaded', () => {
    registerModal();
    Client.init();
    document.addEventListener('click', onActionClick);
    if (display === 'Desktop') {
        DesktopContextmenu.register();
        DesktopSelected.register();
        DesktopDrag.register();
        DesktopScroll.register();
        DesktopSort.register();
        document.addEventListener('click', closeDropdowns);
        document.addEventListener('htmx:afterSettle', closeDropdowns);
        document.addEventListener('click', openPluginScriptOnClick);
        Workspace.init();
        NodeGraph.init();
        Workspace.onExternalStateChange(applyExternalState);
        Workspace.onStatePersisted(scheduleRemotePush);
        document.addEventListener('visibilitychange', () => {
            if (document.visibilityState !== 'visible')
                return;
            const stored = Workspace.peekStoredState();
            if (stored)
                applyExternalState(stored);
            fetchRemoteState();
        });
        fetchRemoteState();
        const homeCanvas = document.getElementById('home-canvas');
        if (homeCanvas)
            Home.mount(homeCanvas);
        setWindowProvider((title, winOpts) => {
            const h = Workspace.openWindow('__viewer__', {
                title, width: winOpts?.width ?? 680, height: winOpts?.height ?? 460,
                id: winOpts?.id, x: winOpts?.x, y: winOpts?.y,
            });
            return {
                body: h.body,
                root: h.root,
                show() { h.show(); },
                close() { h.close(); },
                addCloseListener(cb) {
                    const prev = h.onClose;
                    h.onClose = () => { prev?.(); cb(); };
                },
                updateState(s) { Workspace.setWindowPluginState(h.id, s); },
            };
        });
        Workspace.onWindowPluginStateChanged((windowId, pluginName, state) => {
            if (pluginName !== '__viewer__' || !viewer)
                return;
            const vs = state;
            if (vs?.path && vs.path !== viewer.currentPath)
                viewer.navigateTo(vs.path, vs.mime, vs.targetId);
        });
    }
    if (display === 'Mobile') {
        MobileCloseSidebar.register();
        MobileSelected.register();
        MobilePanel.register();
        DesktopSort.register();
        document.querySelector('#table')?.addEventListener('contextmenu', e => e.preventDefault());
    }
    document.addEventListener('filehub:themeChanged', handleThemeChanged);
    document.addEventListener('click', openViewerOnClick);
    document.addEventListener('click', openBlankOnClick);
    document.body.addEventListener('htmx:responseError', handleError);
    document.body.addEventListener('htmx:beforeRequest', (e) => {
        const targetIsIndex = e.detail.target?.id === 'index';
        const triggerWantsSpinner = e.detail.elt?.getAttribute('hx-indicator') === '#global-spinner';
        if (!targetIsIndex && !triggerWantsSpinner)
            return;
        document.getElementById('view')?.classList.add('view-loading');
        document.getElementById('global-spinner')?.classList.add('htmx-request');
    });
    const clearViewLoading = () => {
        document.getElementById('view')?.classList.remove('view-loading');
        document.getElementById('global-spinner')?.classList.remove('htmx-request');
    };
    document.body.addEventListener('htmx:afterSwap', clearViewLoading);
    document.body.addEventListener('htmx:responseError', clearViewLoading);
    document.body.addEventListener('htmx:afterSettle', () => {
        if (display === 'Desktop') {
            DesktopScroll.rebind();
            DesktopSelected.collectFromHtml();
            updatePluginToolbarActions();
            patchRegisterPlugin();
            const homeCanvas = document.getElementById('home-canvas');
            if (homeCanvas && !Home.isMounted()) {
                Home.mount(homeCanvas);
            }
            else if (!homeCanvas && Home.isMounted()) {
                Home.unmount();
            }
        }
        initTomlEditors();
        initPluginToggles();
        if (display === 'Desktop')
            initVideoHover();
    });
    if (display === 'Desktop') {
        patchRegisterPlugin();
        restoreNodeWindows();
    }
    document.addEventListener('animationend', (e) => {
        const el = e.target;
        if (e.animationName === 'pastedFlash') {
            el.classList.remove('pasted-new');
        }
    });
    initTomlEditors();
    initPluginToggles();
    if (display === 'Desktop')
        initVideoHover();
});
if ('serviceWorker' in navigator && window.top === window.self) {
    window.addEventListener('load', () => {
        navigator.serviceWorker.register('/static/serviceWorker.js', { type: 'module' })
            .then(reg => console.log('Service worker registered:', reg))
            .catch(err => console.error('Service worker registration failed:', err));
    });
}
window.addEventListener('beforeunload', async () => {
    await Client.filehubFetch('/init', {
        method: 'POST',
        headers: { 'Content-Type': 'application/x-www-form-urlencoded' },
        body: new URLSearchParams({ res: window.innerWidth + 'x' + window.innerHeight }),
    });
});
startListenSSE();
setInterval(() => {
    if (!evtSource || evtSource.readyState === EventSource.CLOSED) {
        evtSource = null;
        startListenSSE();
    }
}, 5000);
function handleThemeChanged() {
    const oldLink = document.querySelector('link[rel="stylesheet"][href*="/theme.css"]');
    if (!oldLink)
        return;
    const newLink = oldLink.cloneNode();
    newLink.href = '/theme.css?v=' + Date.now();
    newLink.onload = () => oldLink.remove();
    oldLink.parentNode.insertBefore(newLink, oldLink.nextSibling);
}
function onActionClick(e) {
    const btn = e.target.closest('[data-action]');
    if (!btn)
        return;
    switch (btn.dataset.action) {
        case 'new-folder':
            showNewFolderModal();
            break;
        case 'new-file':
            showNewFileModal();
            break;
        case 'toggle-theme':
            handleToggleTheme(btn);
            break;
        case 'toggle-sidebar':
            handleToggleSidebar();
            break;
        case 'debug-window':
            openDebugWindow();
            break;
    }
}
async function handleToggleTheme(btn) {
    const current = btn.dataset.currentTheme;
    const next = current === 'light' ? 'dark' : 'light';
    btn.dataset.currentTheme = next;
    const icon = btn.querySelector('i');
    if (icon)
        icon.className = next === 'dark' ? 'bx bxs-sun' : 'bx bxs-moon';
    const t = i18n();
    btn.dataset.tooltip = next === 'dark' ? t.control_panel_light : t.control_panel_dark;
    await Client.filehubFetch('/theme/toggle');
    document.dispatchEvent(new Event('filehub:themeChanged'));
}
function handleToggleSidebar() {
    document.getElementById('index')?.classList.toggle('sidebar-collapsed');
    Client.filehubFetch('/sidebar/toggle');
}
function handleError(e) {
    const xhr = e.detail.xhr;
    const status = xhr.status;
    let message = xhr.responseText;
    if (!message) {
        const statusMessages = {
            400: 'Bad Request', 401: 'Unauthorized', 402: 'Payment required',
            403: 'Forbidden resource', 404: 'Resource not found', 500: 'Server internal error',
        };
        message = statusMessages[status] ?? 'Something went wrong';
    }
    Balloon.pushBalloon({ kind: 'ErrorMsg', msg: `${message} ${status}`, duration: balloonWaitTime });
}
function openViewerOnClick(e) {
    const el = e.target.closest('[data-action="open-viewer"]');
    if (!el)
        return;
    const path = (el.closest('[data-path]') ?? el).dataset.path ?? '';
    if (!path)
        return;
    const targetId = Client.getCurrentTargetId() ?? undefined;
    viewer = new Viewer(path, undefined, undefined, targetId);
    viewer.show();
}
function openPluginScriptOnClick(e) {
    const el = e.target.closest('[data-action="plugin-script"]');
    if (!el)
        return;
    const script = el.dataset.pluginScript ?? '';
    if (!script)
        return;
    const row = el.closest('[data-path]');
    const filePath = row?.dataset.path ?? '';
    const fileName = row?.dataset.name ?? '';
    const fileMime = row?.dataset.mime ?? '';
    runPluginScript(script, filePath, fileName, fileMime, '');
}
function openBlankOnClick(e) {
    const el = e.target.closest('[data-action="open-blank"]');
    if (!el)
        return;
    const path = (el.closest('[data-path]') ?? el).dataset.path ?? '';
    if (path) {
        const targetId = Client.getCurrentTargetId();
        const targetParam = targetId ? `&target=${encodeURIComponent(targetId)}` : '';
        window.open(`/serve?file=${path}${targetParam}`, '_blank');
    }
}
function initVideoHover() {
    document.querySelectorAll('video.thumbnail-video').forEach(video => {
        if (video._hoverInited)
            return;
        video._hoverInited = true;
        const thumb = video.closest('.thumbnail');
        if (!thumb)
            return;
        thumb.addEventListener('mouseenter', () => { video.play().catch(() => { }); });
        thumb.addEventListener('mouseleave', () => { video.pause(); video.currentTime = 0; });
    });
}
function closeDropdowns(e) {
    const target = e?.target;
    if (target?.matches('.dropdown *') || target?.matches('.dropdown-content *'))
        return;
    document.getElementById('contextmenu')?.dispatchEvent(new Event('Close'));
    const table = document.getElementById('table');
    if (table)
        table.style.pointerEvents = 'auto';
}
function htmxProcessOOB(data) {
    if (data.htmxResponse) {
        htmx.swap(document.body, data.htmxResponse, { swapStyle: 'none' });
    }
}
// ---------------------------------------------------------------------------
// TOML editor
// ---------------------------------------------------------------------------
function highlightToml(raw) {
    const esc = (s) => s.replace(/&/g, '&amp;').replace(/</g, '&lt;').replace(/>/g, '&gt;');
    const hlValue = (val) => {
        const t = val.trim();
        if (t.startsWith('"') || t.startsWith("'"))
            return `<span class="hl-string">${esc(val)}</span>`;
        if (t === 'true' || t === 'false')
            return `<span class="hl-bool">${esc(val)}</span>`;
        if (/^-?\d/.test(t))
            return `<span class="hl-number">${esc(val)}</span>`;
        return esc(val);
    };
    return raw.split('\n').map(line => {
        if (/^\s*#/.test(line))
            return `<span class="hl-comment">${esc(line)}</span>`;
        if (/^\s*\[/.test(line))
            return `<span class="hl-section">${esc(line)}</span>`;
        const eqIdx = line.indexOf('=');
        if (eqIdx !== -1) {
            const keyPart = line.slice(0, eqIdx);
            const valPart = line.slice(eqIdx + 1);
            return `<span class="hl-key">${esc(keyPart)}</span>=${hlValue(valPart)}`;
        }
        return esc(line);
    }).join('\n') + '\n';
}
function autoResizeTextarea(textarea) {
    textarea.style.height = 'auto';
    textarea.style.height = textarea.scrollHeight + 'px';
}
function initTomlEditor(textarea) {
    if (textarea._tomlInited)
        return;
    textarea._tomlInited = true;
    const pre = textarea.previousElementSibling;
    if (!pre?.classList.contains('toml-highlight'))
        return;
    const update = () => {
        pre.innerHTML = highlightToml(textarea.value);
        autoResizeTextarea(textarea);
    };
    textarea.addEventListener('input', update);
    textarea.addEventListener('keydown', (e) => {
        if (e.key === 's' && (e.ctrlKey || e.metaKey)) {
            e.preventDefault();
            textarea.closest('form')?.requestSubmit();
        }
        if (e.key === 'Tab') {
            e.preventDefault();
            const start = textarea.selectionStart;
            const end = textarea.selectionEnd;
            textarea.value = textarea.value.slice(0, start) + '  ' + textarea.value.slice(end);
            textarea.selectionStart = textarea.selectionEnd = start + 2;
            update();
        }
    });
    update();
}
function initTomlEditors() {
    document.querySelectorAll('textarea.toml-textarea')
        .forEach(initTomlEditor);
}
function executeJsPluginToolbarEntry(entry, filePath, fileName, fileMime, pluginName) {
    if (typeof entry.script === 'function') {
        entry.script({ filePath, fileName, mimeType: fileMime }, createPluginUI(pluginName));
    }
    else if (typeof entry.script === 'string') {
        runPluginScript(entry.script, filePath, fileName, fileMime, pluginName);
    }
    else if (entry.url) {
        const url = entry.url
            .replace('{file_path}', encodeURIComponent(filePath))
            .replace('{file_name}', encodeURIComponent(fileName))
            .replace('{mime_type}', encodeURIComponent(fileMime));
        window.open(url, '_blank');
    }
}
function updatePluginToolbarActions() {
    const container = document.getElementById('plugin-toolbar-actions');
    if (!container)
        return;
    const plugins = (typeof filehubPlugins !== 'undefined' && filehubPlugins) ? filehubPlugins : [];
    const selected = Array.from(document.querySelectorAll('#table .table-item.selected'));
    const files = selected.filter(el => el.dataset.ftype !== 'dir');
    container.innerHTML = '';
    if (files.length !== 1)
        return;
    const file = files[0];
    const filePath = file.dataset.path ?? '';
    const fileName = file.dataset.name ?? '';
    const fileMime = file.dataset.mime ?? '';
    for (const plugin of plugins) {
        for (const entry of plugin.toolbar) {
            if (!fileMime.startsWith(entry.mime))
                continue;
            const btn = document.createElement('button');
            btn.className = 'btn btn-control plugin-toolbar-btn';
            btn.textContent = entry.label;
            btn.addEventListener('click', async () => {
                if (entry.action.type === 'script') {
                    runPluginScript(entry.action.value, filePath, fileName, fileMime, plugin.name);
                    return;
                }
                const urlTemplate = entry.action.value;
                const needsShare = urlTemplate.includes('{share_url}');
                const enc = encodeURIComponent(filePath);
                const targetId = Client.getCurrentTargetId() ?? '';
                const targetParam = targetId ? `&target=${encodeURIComponent(targetId)}` : '';
                const downloadUrl = `${window.location.origin}/download?file=${enc}${targetParam}`;
                if (needsShare) {
                    const lookupRes = await Client.filehubFetch(`/share/for-file?file=${enc}`);
                    let hash;
                    if (lookupRes.ok) {
                        hash = await lookupRes.text();
                    }
                    else {
                        if (!confirm(`"${fileName}" is not shared. Create a public share link?`))
                            return;
                        const createRes = await Client.filehubFetch(`/share/auto?file=${enc}`, { method: 'POST' });
                        if (!createRes.ok) {
                            alert('Failed to create share link.');
                            return;
                        }
                        hash = await createRes.text();
                    }
                    const shareUrl = `${window.location.origin}/s/${hash}/file?file=${enc}`;
                    const url = urlTemplate
                        .replace('{file_path}', encodeURIComponent(filePath))
                        .replace('{file_name}', encodeURIComponent(fileName))
                        .replace('{mime_type}', encodeURIComponent(fileMime))
                        .replace('{download_url}', encodeURIComponent(downloadUrl))
                        .replace('{share_url}', encodeURIComponent(shareUrl));
                    window.open(url, '_blank');
                }
                else {
                    const url = urlTemplate
                        .replace('{file_path}', encodeURIComponent(filePath))
                        .replace('{file_name}', encodeURIComponent(fileName))
                        .replace('{mime_type}', encodeURIComponent(fileMime))
                        .replace('{download_url}', encodeURIComponent(downloadUrl))
                        .replace('{share_url}', '');
                    window.open(url, '_blank');
                }
            });
            container.appendChild(btn);
        }
    }
    const jsPlugins = window.filehub?._jsPlugins ?? [];
    for (const plugin of jsPlugins) {
        for (const entry of (plugin.toolbar ?? [])) {
            if (!fileMime.startsWith(entry.mime))
                continue;
            const btn = document.createElement('button');
            btn.className = 'btn btn-control plugin-toolbar-btn';
            btn.textContent = entry.label ?? plugin.name;
            btn.addEventListener('click', () => {
                executeJsPluginToolbarEntry(entry, filePath, fileName, fileMime, plugin.name);
            });
            container.appendChild(btn);
        }
    }
}
function openNodeWindow(savedWin) {
    const def = NodeGraph.getDef(savedWin.pluginName);
    if (!def)
        return null;
    Workspace.setRestoreWorkspaceId(savedWin.workspaceId);
    const { inputs, output } = NodeGraph.preparePorts(savedWin.pluginName, def);
    let restoredHandle = null;
    const baseUi = createPluginUI(savedWin.pluginName);
    const patchedUi = {
        ...baseUi,
        window(opts = {}) {
            const handle = Workspace.openWindow(savedWin.pluginName, {
                ...opts,
                id: savedWin.id,
                title: savedWin.title,
                x: savedWin.x,
                y: savedWin.y,
                width: savedWin.width,
                height: savedWin.height,
            });
            restoredHandle = handle;
            return handle;
        },
    };
    def.run(inputs, output, patchedUi);
    Workspace.setRestoreWorkspaceId(null);
    if (restoredHandle && savedWin.minimized) {
        restoredHandle.minimize();
    }
    return restoredHandle;
}
// A window is "managed" if reconcileWindows knows how to open and close it.
// Every type added to the opening pass must also appear here.
function isManagedWindow(pluginName) {
    return NodeGraph.getDef(pluginName) !== undefined || pluginName === '__viewer__';
}
export function reconcileWindows(newWindows, newCables) {
    Workspace.beginBatchRestore();
    const currentAllIds = new Set(Workspace.getWindowIds());
    const currentManagedIds = new Set([...currentAllIds].filter(id => {
        const info = Workspace.getWindowInfo(id);
        return info && isManagedWindow(info.pluginName);
    }));
    const newWinMap = new Map(newWindows.map(w => [w.id, w]));
    // Close managed windows absent from new state
    for (const id of currentManagedIds) {
        if (!newWinMap.has(id))
            Workspace.closeWindowNow(id);
    }
    // Open managed windows new to this state
    for (const savedWin of newWindows) {
        if (currentAllIds.has(savedWin.id))
            continue;
        if (NodeGraph.getDef(savedWin.pluginName) !== undefined) {
            openNodeWindow(savedWin);
        }
        else if (savedWin.pluginName === '__viewer__') {
            openViewerWindow(savedWin);
        }
    }
    // Diff cables against the now-current window set
    const existingIds = new Set(Workspace.getWindowIds());
    const currentCableSet = new Set(NodeGraph.getCablesState()
        .filter(c => existingIds.has(c.fromWindowId) && existingIds.has(c.toWindowId))
        .map(c => `${c.fromWindowId}|${c.toWindowId}|${c.toPortName}`));
    const newCableSet = new Set(newCables
        .filter(c => existingIds.has(c.fromWindowId) && existingIds.has(c.toWindowId))
        .map(c => `${c.fromWindowId}|${c.toWindowId}|${c.toPortName}`));
    for (const key of currentCableSet) {
        if (!newCableSet.has(key)) {
            const [from, to, port] = key.split('|');
            NodeGraph.removeCableByEndpoints(from, to, port);
        }
    }
    for (const c of newCables) {
        const key = `${c.fromWindowId}|${c.toWindowId}|${c.toPortName}`;
        if (!currentCableSet.has(key) && existingIds.has(c.fromWindowId) && existingIds.has(c.toWindowId)) {
            NodeGraph.restoreCable(c.fromWindowId, c.toWindowId, c.toPortName, c.updatedAt ?? 0);
        }
    }
    Workspace.commitBatchRestore();
}
function activeHLinksChanged(state) {
    const wsId = Workspace.getActiveWorkspaceId();
    const incoming = state.workspaces.find(ws => ws.id === wsId);
    if (!incoming)
        return false;
    const local = Workspace.getHLinks();
    if (incoming.hLinks.length !== local.length)
        return true;
    const localTs = new Map(local.map(h => [h.id, h.updatedAt]));
    return incoming.hLinks.some(h => (h.updatedAt ?? 0) > (localTs.get(h.id) ?? 0));
}
function windowsOrCablesChanged(state) {
    const currentIds = new Set(Workspace.getWindowIds());
    const incomingIds = new Set(state.windows.map(w => w.id));
    if (currentIds.size !== incomingIds.size)
        return true;
    for (const id of incomingIds)
        if (!currentIds.has(id))
            return true;
    const currentCables = new Set(NodeGraph.getCablesState().map(c => `${c.fromWindowId}|${c.toWindowId}|${c.toPortName}`));
    if (currentCables.size !== state.cables.length)
        return true;
    return state.cables.some(c => !currentCables.has(`${c.fromWindowId}|${c.toWindowId}|${c.toPortName}`));
}
function applyExternalState(state) {
    const prevActiveWsId = Workspace.getActiveWorkspaceId();
    const needsHomeRefresh = activeHLinksChanged(state);
    const needsWinReconcile = windowsOrCablesChanged(state);
    Workspace.applyExternalData(state);
    const wsChanged = Workspace.getActiveWorkspaceId() !== prevActiveWsId;
    if (needsWinReconcile)
        reconcileWindows(state.windows, state.cables);
    if ((needsHomeRefresh || wsChanged) && Home.isMounted())
        Home.refresh();
}
function openViewerWindow(savedWin) {
    const vs = savedWin.pluginState;
    if (!vs?.path)
        return;
    Workspace.setRestoreWorkspaceId(savedWin.workspaceId);
    const v = new Viewer(vs.path, undefined, vs.mime, vs.targetId);
    v.setWinOpts({ id: savedWin.id, x: savedWin.x, y: savedWin.y, width: savedWin.width, height: savedWin.height });
    viewer = v;
    v.show();
    if (savedWin.minimized)
        Workspace.getWindowInfo(savedWin.id)?.handle.minimize();
    Workspace.setRestoreWorkspaceId(null);
}
function restoreNodeWindows() {
    const restore = Workspace.takePendingRestore();
    if (!restore)
        return;
    reconcileWindows(restore.windows, restore.cables);
}
// Wrap window.filehub.registerPlugin so node defs are picked up automatically
// each time plugins are (re-)registered after an htmx swap.
function patchRegisterPlugin() {
    if (!window.filehub)
        return;
    const original = window.filehub.registerPlugin.bind(window.filehub);
    window.filehub.registerPlugin = (def) => {
        original(def);
        if (def.node)
            NodeGraph.registerDef(def.name, def.node);
    };
    // Re-register already-loaded plugins in case this runs after the IIFEs
    for (const p of window.filehub._jsPlugins) {
        if (p.node)
            NodeGraph.registerDef(p.name, p.node);
    }
}
function runPluginScript(script, filePath, fileName, fileMime, pluginName) {
    try {
        const run = new Function(script + '\nreturn run;')();
        if (typeof run !== 'function') {
            console.error('Plugin script must define a function named "run"');
            return;
        }
        run({ filePath, fileName, mimeType: fileMime }, createPluginUI(pluginName));
    }
    catch (e) {
        console.error('Plugin script error:', e);
    }
}
function initPluginToggles() {
    document.querySelectorAll('.plugin-item-header').forEach(header => {
        if (header._toggleInited)
            return;
        header._toggleInited = true;
        header.addEventListener('click', (e) => {
            if (e.target.closest('button'))
                return;
            const item = header.closest('.plugin-item');
            if (!item)
                return;
            item.classList.toggle('expanded');
            if (item.classList.contains('expanded')) {
                initTomlEditors();
            }
        });
    });
}
// ---------------------------------------------------------------------------
// ---------------------------------------------------------------------------
// Remote workspace state sync
// ---------------------------------------------------------------------------
let _remotePushTimer = null;
function scheduleRemotePush(state) {
    if (_remotePushTimer)
        clearTimeout(_remotePushTimer);
    _remotePushTimer = setTimeout(() => pushRemoteState(state), 300);
}
async function pushRemoteState(state) {
    _remotePushTimer = null;
    try {
        Debug.logWorkspaceSend(`${state.workspaces.length} ws, ${state.windows.length} win`);
        const res = await Client.filehubFetch('/workspace/state', {
            method: 'PUT',
            headers: { 'Content-Type': 'application/json' },
            body: JSON.stringify(state),
        });
        if (res.ok) {
            const ack = await res.json();
            Workspace.setLastServerVersion(ack.serverVersion);
            Debug.logWorkspaceSend(`ack serverVersion=${ack.serverVersion}`);
        }
        else {
            Debug.logWorkspaceSend(`error ${res.status}`);
        }
    }
    catch (err) {
        Debug.logWorkspaceSend(`exception: ${err}`);
    }
}
async function fetchRemoteState() {
    try {
        const res = await Client.filehubFetch('/workspace/state');
        if (!res.ok) {
            Debug.logWorkspaceRecv(`error ${res.status}`);
            return;
        }
        const data = await res.json();
        if (data.state && data.serverVersion > Workspace.getLastServerVersion()) {
            Workspace.setLastServerVersion(data.serverVersion);
            Debug.logWorkspaceRecv(`serverVersion=${data.serverVersion} ${data.state.workspaces.length} ws`);
            applyExternalState(data.state);
        }
        else {
            Debug.logWorkspaceRecv(`no-op serverVersion=${data.serverVersion} (local=${Workspace.getLastServerVersion()})`);
        }
    }
    catch (err) {
        Debug.logWorkspaceRecv(`exception: ${err}`);
    }
}
function startListenSSE() {
    if (evtSource && evtSource.readyState !== EventSource.CLOSED)
        return;
    evtSource = new EventSource('/listen');
    evtSource.onerror = () => {
        // EventSource auto-reconnects on transient errors; only intervene when
        // it gives up and enters CLOSED state permanently.
        if (evtSource?.readyState === EventSource.CLOSED) {
            evtSource = null;
            setTimeout(startListenSSE, 3000);
        }
    };
    evtSource.onmessage = event => {
        console.log('New update:', JSON.parse(event.data));
    };
    evtSource.addEventListener('Pong', () => console.log('pong'));
    evtSource.addEventListener('TaskCompleted', e => {
        const data = JSON.parse(e.data);
        const label = taskLabels.get(data.taskId) ?? 'Task';
        taskLabels.delete(data.taskId);
        htmxProcessOOB(data);
        Balloon.deleteLongLivedBalloon(data.taskId);
        Balloon.pushBalloon({ kind: 'InfoMsg', msg: `${label} complete`, duration: 3000 });
    });
    evtSource.addEventListener('TaskFailed', e => {
        const data = JSON.parse(e.data);
        const label = taskLabels.get(data.taskId) ?? 'Task';
        taskLabels.delete(data.taskId);
        htmxProcessOOB(data);
        Balloon.deleteLongLivedBalloon(data.taskId);
        Balloon.pushBalloon({ kind: 'ErrorMsg', msg: `${label} failed`, duration: 5000 });
    });
    evtSource.addEventListener('DeleteProgressed', e => {
        const data = JSON.parse(e.data);
        taskLabels.set(data.taskId, 'Delete');
        htmxProcessOOB(data);
        Balloon.pushBalloon({ kind: 'ProgressedMsg', msg: 'Deleting', taskId: data.taskId, progress: data.progress });
    });
    evtSource.addEventListener('PasteProgressed', e => {
        const data = JSON.parse(e.data);
        taskLabels.set(data.taskId, 'Paste');
        htmxProcessOOB(data);
        Balloon.pushBalloon({ kind: 'ProgressedMsg', msg: 'Pasting', taskId: data.taskId, progress: data.progress });
    });
    evtSource.addEventListener('MoveProgressed', e => {
        const data = JSON.parse(e.data);
        taskLabels.set(data.taskId, 'Move');
        htmxProcessOOB(data);
        Balloon.pushBalloon({ kind: 'ProgressedMsg', msg: 'Moving', taskId: data.taskId, progress: data.progress });
    });
    evtSource.addEventListener('UploadProgressed', e => {
        const data = JSON.parse(e.data);
        taskLabels.set(data.taskId, 'Upload');
        htmxProcessOOB(data);
        Balloon.pushBalloon({ kind: 'ProgressedMsg', msg: 'Uploading', taskId: data.taskId, progress: data.progress });
    });
    evtSource.addEventListener('WorkspaceStateChanged', e => {
        const data = JSON.parse(e.data);
        if (data.serverVersion > Workspace.getLastServerVersion()) {
            Workspace.setLastServerVersion(data.serverVersion);
            Debug.logWorkspaceEvent(`serverVersion=${data.serverVersion} ${data.state.workspaces.length} ws`);
            applyExternalState(data.state);
        }
        else {
            Debug.logWorkspaceEvent(`stale serverVersion=${data.serverVersion} (local=${Workspace.getLastServerVersion()}), skipped`);
        }
    });
}
function openDebugWindow() {
    const handle = Workspace.openWindow('__debug__', { title: 'Debug', width: 820, height: 560, transient: true });
    handle.body.classList.add('debug-window-body');
    const content = handle.body;
    // ---- tab: state ----
    const stateEl = document.createElement('div');
    stateEl.className = 'debug-tab-panel';
    function stateRow(k, v) {
        return `<div class="debug-state-row"><span class="debug-state-key">${esc(k)}</span><span class="debug-state-val">${esc(v)}</span></div>`;
    }
    function stateBlock(label, rows) {
        const body = rows.length ? rows.join('') : '<div class="debug-state-empty">(empty)</div>';
        return `<div class="debug-state-block"><div class="debug-window-section-label">${label}</div>${body}</div>`;
    }
    function renderStateBlocks() {
        const cookieRows = document.cookie.split(';')
            .map(c => c.trim()).filter(Boolean)
            .map(c => { const eq = c.indexOf('='); return stateRow(eq >= 0 ? c.slice(0, eq) : c, eq >= 0 ? c.slice(eq + 1) : ''); });
        const ssRows = Object.entries(sessionStorage)
            .map(([k, v]) => stateRow(k, v.length > 80 ? v.slice(0, 80) + '…' : v));
        const lsRows = Object.keys(localStorage)
            .map(k => { const v = localStorage.getItem(k) ?? ''; return stateRow(k, v.length > 60 ? `${v.length} chars` : v); });
        return stateBlock('cookies', cookieRows)
            + stateBlock('sessionStorage', ssRows)
            + stateBlock('localStorage', lsRows);
    }
    stateEl.innerHTML = `
    <div class="debug-window-section">
      <div class="debug-window-section-label">Clear individual stores</div>
      <div class="debug-window-actions">
        <button class="btn btn-accent debug-btn" id="debug-clear-ls">localStorage</button>
        <button class="btn btn-accent debug-btn" id="debug-clear-ss">sessionStorage</button>
        <button class="btn btn-accent debug-btn" id="debug-clear-cookies">cookies</button>
        <button class="btn btn-accent debug-btn" id="debug-logout">logout</button>
      </div>
    </div>
    <div class="debug-window-sep"></div>
    <div class="debug-window-section">
      <div class="debug-window-section-label">Tabula rasa — clears everything and reloads</div>
      <button class="btn btn-accent debug-btn" id="debug-tabula-rasa">Tabula rasa</button>
    </div>
    <div class="debug-window-sep"></div>
    <div id="debug-state-display">${renderStateBlocks()}</div>`;
    // ---- tab: workspace sync log ----
    const logEl = document.createElement('div');
    logEl.className = 'debug-tab-panel';
    const logContainer = document.createElement('div');
    logContainer.className = 'debug-sync-log';
    const dirLabel = { send: '→', recv: '←', event: '⚡' };
    const entries = Debug.getSyncLog();
    if (entries.length === 0) {
        logContainer.innerHTML = '<div class="debug-sync-log-empty">No sync events recorded yet.</div>';
    }
    else {
        logContainer.innerHTML = entries.map(e => {
            const time = new Date(e.ts).toISOString().slice(11, 23);
            return `<div class="debug-sync-row debug-sync-${e.dir}">` +
                `<span class="debug-sync-time">${esc(time)}</span>` +
                `<span class="debug-sync-dir">${dirLabel[e.dir]}</span>` +
                `<span class="debug-sync-label">${esc(e.label)}</span>` +
                `<span class="debug-sync-detail">${esc(e.detail)}</span>` +
                `</div>`;
        }).join('');
    }
    logEl.appendChild(logContainer);
    const tabs = makeTabs([
        { label: 'State', content: stateEl },
        { label: 'Workspace Sync Log', content: logEl },
    ]);
    content.appendChild(tabs);
    const unsubscribe = Debug.onSyncLog(e => {
        const atBottom = logContainer.scrollHeight - logContainer.scrollTop <= logContainer.clientHeight + 4;
        logContainer.querySelector('.debug-sync-log-empty')?.remove();
        const time = new Date(e.ts).toISOString().slice(11, 23);
        const row = document.createElement('div');
        row.className = `debug-sync-row debug-sync-${e.dir}`;
        row.innerHTML =
            `<span class="debug-sync-time">${esc(time)}</span>` +
                `<span class="debug-sync-dir">${dirLabel[e.dir]}</span>` +
                `<span class="debug-sync-label">${esc(e.label)}</span>` +
                `<span class="debug-sync-detail">${esc(e.detail)}</span>`;
        logContainer.appendChild(row);
        if (atBottom)
            logContainer.scrollTop = logContainer.scrollHeight;
    });
    handle.show();
    logContainer.scrollTop = logContainer.scrollHeight;
    const prevOnClose = handle.onClose;
    handle.onClose = () => { unsubscribe(); prevOnClose?.(); };
    async function serverLogout() {
        try {
            await fetch('/logout', { method: 'POST' });
        }
        catch { }
    }
    function refreshStateDisplay() {
        stateEl.querySelector('#debug-state-display').innerHTML = renderStateBlocks();
    }
    stateEl.querySelector('#debug-clear-ls').addEventListener('click', () => {
        localStorage.clear();
        stateEl.querySelector('#debug-clear-ls').textContent = 'cleared ✓';
        refreshStateDisplay();
    });
    stateEl.querySelector('#debug-clear-ss').addEventListener('click', () => {
        sessionStorage.clear();
        stateEl.querySelector('#debug-clear-ss').textContent = 'cleared ✓';
        refreshStateDisplay();
    });
    stateEl.querySelector('#debug-clear-cookies').addEventListener('click', () => {
        document.cookie.split(';').forEach(c => {
            const name = c.split('=')[0].trim();
            document.cookie = `${name}=;expires=Thu, 01 Jan 1970 00:00:00 GMT;path=/`;
        });
        stateEl.querySelector('#debug-clear-cookies').textContent = 'cleared ✓';
        refreshStateDisplay();
    });
    stateEl.querySelector('#debug-logout').addEventListener('click', async () => {
        await serverLogout();
        stateEl.querySelector('#debug-logout').textContent = 'done ✓';
    });
    stateEl.querySelector('#debug-tabula-rasa').addEventListener('click', async () => {
        localStorage.clear();
        sessionStorage.clear();
        await serverLogout();
        window.location.href = '/';
    });
}
