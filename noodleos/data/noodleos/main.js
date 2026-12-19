'use strict';
import * as Balloon from './widget.js';
import * as Cookie from './cookie.js';
import * as DesktopContextmenu from './hdesktop/contextmenu.js';
import * as DesktopDrag from './hdesktop/drag.js';
import * as PluginInstall from './hdesktop/pluginInstall.js';
import * as TargetHealth from './hdesktop/targetHealth.js';
import * as Palette from './hdesktop/palette.js';
import * as LiveFolder from './liveFolder.js';
import * as PluginScripts from './hdesktop/pluginScripts.js';
import * as ScriptEditor from './hdesktop/scriptEditor.js';
import * as CodeEditor from './codeEditor.js';
import * as DesktopScroll from './hdesktop/scroll.js';
import * as DesktopSelected from './hdesktop/selected.js';
import * as DesktopSort from './hdesktop/sort.js';
import * as Thumbnails from './hdesktop/thumbnails.js';
import * as MobileCloseSidebar from './hmobile/closeSidebar.js';
import * as MobilePanel from './hmobile/panel.js';
import * as MobileSelected from './hmobile/selected.js';
import { registerModal } from './widget.js';
import { showNewFileModal, showNewFolderModal } from './hshared-modal.js';
import * as Home from './hdesktop/home.js';
import * as Editor from './hdesktop/editor.js';
import * as NodeGraph from './hdesktop/nodeGraph.js';
import * as Workspace from './hdesktop/workspace.js';
import * as Plugins from './hdesktop/pluginLaunch.js';
import * as WorkspaceStore from './workspace/browser.js';
import * as Doc from './workspace/doc.js';
import Viewer, { setWindowProvider } from './viewer.js';
import { createPluginUI } from './hdesktop/pluginUI.js';
import { i18n, tr } from './i18n.js';
import * as Client from './client.js';
import * as PluginLog from './pluginLog.js';
import * as Wallpaper from './wallpaper.js';
import * as Presence from './hdesktop/presence.js';
import './theme.js'; // the light/dark toggle
import * as Sidebar from './sidebar.js';
import * as PluginList from './hdesktop/pluginList.js';
import * as DebugPanel from './hdesktop/debugPanel.js';
import * as Avatar from './avatar.js';
const balloonWaitTime = 2000;
let display = Cookie.getCookie('display');
// Cookie can be stale when switching between desktop/mobile emulation in DevTools.
// Fall back to DOM: control-panel-btn only exists in the mobile template.
if (display === 'Desktop' && document.getElementById('control-panel-btn')) {
    display = 'Mobile';
}
let evtSource;
let workspaceStore = null;
const taskLabels = new Map();
document.addEventListener('DOMContentLoaded', () => {
    PluginLog.install(); // first: report plugins that failed to load
    PluginLog.onProblem(() => PluginList.render());
    document.body.addEventListener('htmx:afterSettle', () => { PluginList.render(); CodeEditor.enhanceAll(); });
    registerModal();
    Client.init();
    document.body.addEventListener('noodleos:sessionExpired', onSessionExpired);
    document.addEventListener('click', onActionClick);
    LiveFolder.init();
    // The page's text is in the language it was drawn in: when the person picks
    // another (Settings), the page is drawn again whole, so all of it changes.
    const drawnIn = i18n().locale;
    document.body.addEventListener('htmx:afterSettle', () => { if (i18n().locale !== drawnIn)
        location.reload(); });
    Sidebar.init();
    if (display === 'Desktop') {
        Wallpaper.init();
        Avatar.init();
        DesktopContextmenu.register();
        DesktopSelected.register();
        DesktopDrag.register();
        PluginInstall.register();
        TargetHealth.init();
        Palette.init({ openSettings: openSettingsWindow, admin: () => i18n().admin });
        PluginScripts.register();
        ScriptEditor.register();
        DesktopScroll.register();
        DesktopSort.register();
        document.addEventListener('click', closeDropdowns);
        document.addEventListener('htmx:afterSettle', closeDropdowns);
        document.addEventListener('click', openInPluginOnClick);
        NodeGraph.init();
        patchRegisterPlugin(); // node plugin defs first, so their windows can be reopened
        setWindowProvider((title, winOpts) => {
            const h = Workspace.openWindow(Doc.VIEWER_PLUGIN, {
                title, width: winOpts?.width ?? 680, height: winOpts?.height ?? 460,
                id: winOpts?.id, x: winOpts?.x, y: winOpts?.y,
            });
            // The viewer's synced state is its location: saved when it navigates here,
            // followed (by this window's own viewer) when another tab or device does.
            const viewerLocation = Workspace.windowState(h.id, Doc.VIEWER_LOCATION_KEY, null);
            return {
                body: h.body,
                root: h.root,
                show() { h.show(); },
                close() { h.close(); },
                addCloseListener(cb) {
                    const prev = h.onClose;
                    h.onClose = () => { prev?.(); cb(); };
                },
                updateState(s) { viewerLocation.set(s); },
                onRemoteState(cb) { viewerLocation.subscribe(loc => { if (isCompleteLocation(loc))
                    cb(loc); }); },
            };
        });
        workspaceStore = WorkspaceStore.start(i18n().workspaceDoc);
        Workspace.init(workspaceStore, windowKinds);
        workspaceStore.pull();
        document.addEventListener('visibilitychange', () => {
            if (document.visibilityState === 'visible')
                workspaceStore?.pull();
        });
        const homeCanvas = document.getElementById('home-canvas');
        if (homeCanvas)
            Home.mount(homeCanvas);
        Workspace.addHomeListener(Home.renderSidebarSummary);
    }
    if (display === 'Mobile') {
        MobileCloseSidebar.register();
        MobileSelected.register();
        MobilePanel.register();
        DesktopSort.register();
        document.querySelector('#table')?.addEventListener('contextmenu', e => e.preventDefault());
    }
    document.addEventListener('click', openViewerOnClick);
    document.addEventListener('click', e => openEditorOnClick(e, display));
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
            Workspace.rerender();
            const homeCanvas = document.getElementById('home-canvas');
            if (homeCanvas && !Home.isMounted()) {
                Home.mount(homeCanvas);
            }
            else if (!homeCanvas && Home.isMounted()) {
                Home.unmount();
            }
            Home.renderSidebarSummary();
        }
        showCurrentFolder();
        if (display === 'Desktop') {
            initVideoHover();
            Thumbnails.scan();
        }
    });
    document.addEventListener('animationend', (e) => {
        const el = e.target;
        if (e.animationName === 'pastedFlash') {
            el.classList.remove('pasted-new');
        }
    });
    showCurrentFolder();
    if (display === 'Desktop') {
        initVideoHover();
        Thumbnails.scan();
    }
});
/** A long path scrolls sideways: keep its end, the current folder, in view. */
function showCurrentFolder() {
    const crumb = document.getElementById('path-breadcrumb');
    if (crumb)
        crumb.scrollLeft = crumb.scrollWidth;
}
if ('serviceWorker' in navigator && window.top === window.self) {
    window.addEventListener('load', () => {
        navigator.serviceWorker.register('/static/serviceWorker.js', { type: 'module' })
            .then(reg => console.log('Service worker registered:', reg))
            .catch(err => console.error('Service worker registration failed:', err));
    });
}
window.addEventListener('beforeunload', async () => {
    if (Client.isSessionExpired())
        return;
    await Client.noodleosFetch('/init', {
        method: 'POST',
        headers: { 'Content-Type': 'application/x-www-form-urlencoded' },
        body: new URLSearchParams({ res: window.innerWidth + 'x' + window.innerHeight }),
    });
});
startListenSSE();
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
        case 'toggle-sidebar':
            handleToggleSidebar();
            break;
        case 'settings-window':
            openSettingsWindow(btn.dataset.at);
            break;
        case 'people-window':
            openPeopleWindow(btn.dataset.at);
            break;
        case 'new-menu':
            DesktopContextmenu.showNewMenu(btn);
            break;
        case 'search-everywhere':
            Palette.open();
            break;
    }
}
/** The Users tool (built in where there are logins: noodleos/data/users.js), at a tab of it if said. */
function openPeopleWindow(at) {
    const tool = Plugins.desktopTools().find(t => t.pluginName === 'Users');
    if (tool)
        Plugins.launchTool(tool, at);
}
function handleToggleSidebar() {
    document.getElementById('index')?.classList.toggle('sidebar-collapsed');
    Client.noodleosFetch('/sidebar/toggle');
}
function handleError(e) {
    const xhr = e.detail.xhr;
    const status = xhr.status;
    if (status === 401)
        return; // handled by onSessionExpired
    let message = xhr.responseText;
    if (!message) {
        const statusMessages = {
            400: tr('Bad Request'), 401: tr('Unauthorized'), 402: tr('Payment required'),
            403: tr('Forbidden resource'), 404: tr('Resource not found'), 500: tr('Server internal error'),
        };
        message = statusMessages[status] ?? tr('Something went wrong');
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
    const row = el.closest('[data-path]') ?? el;
    const targetId = Client.getCurrentTargetId();
    if (targetId)
        new Viewer({ path, mime: row.dataset.mime ?? '', targetId }).show();
}
/** A text file: the editor window on desktop, the editor modal on mobile. */
function openEditorOnClick(e, display) {
    const row = e.target.closest('[data-action="open-editor"]')?.closest('[data-path]');
    const path = row?.dataset.path;
    const targetId = Client.getCurrentTargetId();
    if (!path || !targetId)
        return;
    if (display === 'Desktop') {
        Editor.open({ targetId, path, name: row.dataset.name ?? decodeURIComponent(path).split('/').pop() });
    }
    else {
        htmx.ajax('GET', `/modal/editor?file=${encodeURIComponent(path)}`, { target: '#index', swap: 'beforeend' });
    }
}
/**
 * Opening a file a plugin has a viewer for: the plugin opens it, not us. Listens
 * before the handlers below, and keeps the click from them.
 */
function openInPluginOnClick(e) {
    const el = e.target.closest('[data-action="open-viewer"], [data-action="open-editor"], [data-action="open-blank"], [data-action="open-file"]');
    const row = el?.closest('[data-path]');
    const open = row && Plugins.viewerFor(fileOf(row));
    if (!open)
        return;
    e.stopImmediatePropagation();
    open();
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
/** The toolbar: a button for each plugin entry that takes the one selected file. */
function updatePluginToolbarActions() {
    const container = document.getElementById('plugin-toolbar-actions');
    if (!container)
        return;
    const files = Array.from(document.querySelectorAll('#table .table-item.selected'))
        .filter(el => el.dataset.ftype !== 'dir');
    container.replaceChildren();
    if (files.length !== 1)
        return;
    for (const entry of Plugins.toolbarEntries(fileOf(files[0]))) {
        const btn = document.createElement('button');
        btn.className = 'btn btn-control plugin-toolbar-btn';
        btn.textContent = entry.label;
        btn.addEventListener('click', entry.run);
        container.appendChild(btn);
    }
}
/** A file's row, as plugins are told about it. */
function fileOf(row) {
    return { filePath: row.dataset.path ?? '', fileName: row.dataset.name ?? '', mimeType: row.dataset.mime ?? '' };
}
// ---------------------------------------------------------------------------
// Reopening synced windows (see hdesktop/workspace.ts)
// ---------------------------------------------------------------------------
const windowKinds = {
    canReopen: pluginName => pluginName === Doc.VIEWER_PLUGIN || pluginName === Editor.EDITOR_PLUGIN || NodeGraph.getDef(pluginName) !== undefined,
    reopen: win => win.meta.pluginName === Doc.VIEWER_PLUGIN ? reopenViewerWindow(win)
        : win.meta.pluginName === Editor.EDITOR_PLUGIN ? Editor.reopen({ id: win.id, title: win.meta.title, ...win.geometry })
            : reopenNodeWindow(win),
};
/** Run the node plugin again, with its window opened at the saved id and geometry. */
function reopenNodeWindow(win) {
    const pluginName = win.meta.pluginName;
    const def = NodeGraph.getDef(pluginName);
    if (!def)
        return;
    const { inputs, output } = NodeGraph.preparePorts(pluginName, def);
    PluginLog.guard(pluginName, () => def.run(inputs, output, createPluginUI(pluginName, { id: win.id, title: win.meta.title, ...win.geometry })));
}
function reopenViewerWindow(win) {
    if (!workspaceStore)
        return;
    const loc = Doc.getWindowState(workspaceStore.doc(), win.id, Doc.VIEWER_LOCATION_KEY);
    if (!isCompleteLocation(loc))
        return; // saved by an older version without target or type
    const v = new Viewer(loc);
    v.setWinOpts({ id: win.id, ...win.geometry });
    v.show();
}
function isCompleteLocation(loc) {
    const l = loc;
    return !!l && typeof l.path === 'string' && typeof l.mime === 'string' && typeof l.targetId === 'string' && !!l.targetId;
}
// Wrap window.noodleos.registerPlugin so node defs are picked up automatically
// each time plugins are (re-)registered after an htmx swap. A definition that
// can't work is reported and left out.
const checkedPlugins = new WeakSet();
function acceptPlugin(def) {
    if (def && typeof def === 'object') {
        if (checkedPlugins.has(def))
            return true;
        checkedPlugins.add(def);
    }
    const problem = PluginLog.checkDef(def);
    if (problem) {
        PluginLog.report({ phase: 'register', plugin: def?.name, file: def?._file, message: problem });
        return false;
    }
    if (def.node)
        NodeGraph.registerDef(def.name, def.node);
    return true;
}
function patchRegisterPlugin() {
    const fh = window.noodleos;
    if (!fh)
        return;
    // Already loaded by the page (before this ran): keep the usable ones.
    fh._jsPlugins = fh._jsPlugins.filter(acceptPlugin);
    fh.registerPlugin = (def) => {
        // As the page's loader does: what a file registers is that file's.
        if (def && typeof def === 'object')
            def._file = fh._currentPluginFile ?? undefined;
        if (acceptPlugin(def))
            fh._jsPlugins.push(def);
    };
}
// ---------------------------------------------------------------------------
// ---------------------------------------------------------------------------
// Session expiry
// ---------------------------------------------------------------------------
// Fired once (see Client.markSessionExpired) on the first 401. Stop everything
// that talks to the server, freeze workspace sync so nothing stale gets saved
// or pushed, and cover the page with a notice that leads back to /login.
function onSessionExpired() {
    stopListenSSE();
    workspaceStore?.suspend();
    showSessionExpiredNotice();
}
function showSessionExpiredNotice() {
    if (document.getElementById('session-expired-modal'))
        return;
    const t = i18n();
    const modal = document.createElement('div');
    modal.id = 'session-expired-modal';
    modal.className = 'modal';
    modal.innerHTML = `
    <div class="modal-content session-expired-content">
      <div class="modal-title-bar"><span></span></div>
      <p class="session-expired-body"></p>
      <div class="session-expired-actions">
        <button type="button" class="btn btn-accent"></button>
      </div>
    </div>`;
    modal.querySelector('.modal-title-bar span').textContent = t.session_expired_title;
    modal.querySelector('.session-expired-body').textContent = t.session_expired_body;
    const btn = modal.querySelector('button');
    btn.textContent = t.session_expired_login;
    btn.addEventListener('click', () => { window.location.href = '/login'; });
    document.body.appendChild(modal);
    btn.focus();
}
// EventSource retries by itself on network errors. It gives up (CLOSED) on a
// non-200 response, and it can't tell us the status. So when it gives up, ask
// /listen once with fetch: a 401 means the session is gone (noodleosFetch flags
// it), anything else means try again later.
let _sseReconnectTimer = null;
function scheduleSSEReconnect(delayMs) {
    if (_sseReconnectTimer || Client.isSessionExpired())
        return;
    _sseReconnectTimer = setTimeout(async () => {
        _sseReconnectTimer = null;
        const ac = new AbortController();
        try {
            const res = await Client.noodleosFetch('/listen', { signal: ac.signal, headers: { Accept: 'text/event-stream' } });
            if (res.ok)
                startListenSSE();
            else if (res.status !== 401)
                scheduleSSEReconnect(Math.min(delayMs * 2, 30000));
        }
        catch {
            scheduleSSEReconnect(Math.min(delayMs * 2, 30000));
        }
        finally {
            ac.abort(); // we only wanted the status; drop the probe stream
        }
    }, delayMs);
}
function stopListenSSE() {
    evtSource?.close();
    evtSource = null;
    if (_sseReconnectTimer) {
        clearTimeout(_sseReconnectTimer);
        _sseReconnectTimer = null;
    }
}
function startListenSSE() {
    if (Client.isSessionExpired())
        return;
    if (evtSource && evtSource.readyState !== EventSource.CLOSED)
        return;
    evtSource = new EventSource('/listen');
    evtSource.onerror = () => {
        if (evtSource?.readyState === EventSource.CLOSED) {
            evtSource = null;
            scheduleSSEReconnect(3000);
        }
    };
    evtSource.onmessage = event => {
        console.log('New update:', JSON.parse(event.data));
    };
    evtSource.addEventListener('Pong', () => console.log('pong'));
    evtSource.addEventListener('TaskCompleted', e => {
        const data = JSON.parse(e.data);
        const label = taskLabels.get(data.taskId) ?? tr('Task');
        taskLabels.delete(data.taskId);
        htmxProcessOOB(data);
        Balloon.deleteLongLivedBalloon(data.taskId);
        Balloon.pushBalloon({ kind: 'InfoMsg', msg: `${label} complete`, duration: 3000 });
    });
    evtSource.addEventListener('TaskFailed', e => {
        const data = JSON.parse(e.data);
        const label = taskLabels.get(data.taskId) ?? tr('Task');
        taskLabels.delete(data.taskId);
        htmxProcessOOB(data);
        Balloon.deleteLongLivedBalloon(data.taskId);
        Balloon.pushBalloon({ kind: 'ErrorMsg', msg: `${label} failed`, duration: 5000 });
    });
    evtSource.addEventListener('DeleteProgressed', e => {
        const data = JSON.parse(e.data);
        taskLabels.set(data.taskId, 'Delete');
        htmxProcessOOB(data);
        Balloon.pushBalloon({ kind: 'ProgressedMsg', msg: tr('Deleting'), taskId: data.taskId, progress: data.progress });
    });
    evtSource.addEventListener('PasteProgressed', e => {
        const data = JSON.parse(e.data);
        taskLabels.set(data.taskId, 'Paste');
        htmxProcessOOB(data);
        Balloon.pushBalloon({ kind: 'ProgressedMsg', msg: tr('Pasting'), taskId: data.taskId, progress: data.progress });
    });
    evtSource.addEventListener('MoveProgressed', e => {
        const data = JSON.parse(e.data);
        taskLabels.set(data.taskId, 'Move');
        htmxProcessOOB(data);
        Balloon.pushBalloon({ kind: 'ProgressedMsg', msg: tr('Moving'), taskId: data.taskId, progress: data.progress });
    });
    evtSource.addEventListener('UploadProgressed', e => {
        const data = JSON.parse(e.data);
        taskLabels.set(data.taskId, 'Upload');
        htmxProcessOOB(data);
        Balloon.pushBalloon({ kind: 'ProgressedMsg', msg: tr('Uploading'), taskId: data.taskId, progress: data.progress });
    });
    evtSource.addEventListener('WorkspaceStateChanged', e => {
        const data = JSON.parse(e.data);
        workspaceStore?.fromServer(data.state);
    });
    // This user's desktop is now another document (they entered a room, or
    // left one): load it.
    evtSource.addEventListener('WorkspaceMoved', () => location.reload());
    // The plugins added in Settings changed, here or from another page: run them as they are now.
    evtSource.addEventListener('PluginsChanged', () => {
        void htmx.ajax('GET', '/plugins', { target: '#index', swap: 'none' });
    });
    // The folder on screen isn't what it was (see liveFolder.ts).
    evtSource.addEventListener('FolderChanged', e => {
        LiveFolder.changed(JSON.parse(e.data).at);
    });
    // Someone else in the workspace moved (see hdesktop/presence.ts).
    evtSource.addEventListener('PresenceChanged', e => {
        Presence.fromServer(JSON.parse(e.data).peers);
    });
}
let settingsWindowId = null;
/** Forget the workspace this browser keeps; nothing may write it back meanwhile. */
async function clearWorkspace() {
    workspaceStore?.suspend();
    await workspaceStore?.clearStorage();
}
/**
 * Settings, in a window of its own (local to this tab). Opening it again brings
 * the open one to the front. The panel comes from the server; htmx.ajax swaps
 * it in, so the usual after-swap setup (plugin editors, toggles) runs. Its
 * Debug tab is drawn here (hdesktop/debugPanel.ts).
 */
function openSettingsWindow(tab) {
    // The tab asked for, if there is one (an admin's tab isn't there for anyone else).
    const choose = (body) => {
        const radio = tab ? body.querySelector(`#settings-tab-${CSS.escape(tab)}`) : null;
        if (!radio || radio.checked)
            return;
        radio.checked = true;
        radio.dispatchEvent(new Event('change', { bubbles: true }));
    };
    if (settingsWindowId) {
        Workspace.focusWindow(settingsWindowId);
        const open = Workspace.windowHandle(settingsWindowId);
        if (open)
            choose(open.body);
        return;
    }
    const handle = Workspace.openWindow('__settings__', { title: tr('Settings'), width: 720, height: 640, transient: true });
    handle.body.classList.add('settings-window-body');
    settingsWindowId = handle.id;
    let stopDebug = () => { };
    const prevOnClose = handle.onClose;
    handle.onClose = () => { settingsWindowId = null; stopDebug(); prevOnClose?.(); };
    handle.show();
    htmx.ajax('GET', '/settings', { target: handle.body, swap: 'innerHTML' }).then(() => {
        PluginList.render();
        choose(handle.body);
        const debug = handle.body.querySelector('#settings-debug');
        if (debug)
            stopDebug = DebugPanel.mount(debug, { clearWorkspace });
    });
}
