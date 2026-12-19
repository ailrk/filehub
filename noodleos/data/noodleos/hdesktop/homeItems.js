/*
 * What's on the Home desktop: file links, desktop tools, and boxes that hold
 * some of them. This module knows what each one is: how it's drawn, what
 * opening it does, and how to name it to the workspace doc. Where the icons
 * stand and how they're moved is home.ts.
 */
import * as Workspace from './workspace.js';
import * as Plugins from './pluginLaunch.js';
import * as Editor from './editor.js';
import Viewer from '../viewer.js';
import { fileArt, toolArt } from '../fileArt.js';
/** The icons on the desktop itself. A box comes with what's in it; an empty box isn't shown. */
export function onDesktop() {
    const links = Workspace.getHLinks().map(link => ({ kind: 'link', link }));
    const placed = Workspace.getToolIcons();
    const width = document.getElementById('home-canvas')?.clientWidth || window.innerWidth;
    // Tools nobody has moved yet stand in a column at the right edge, each in
    // the first place down it that nothing else has.
    const column = Math.max(0, width - 140);
    const taken = Object.values(placed).filter(at => at.box === null);
    const free = () => {
        for (let y = 64;; y += 120) {
            if (!taken.some(at => Math.abs(at.x - column) < 100 && Math.abs(at.y - y) < 100))
                return { x: column, y, box: null };
        }
    };
    const tools = Plugins.desktopTools().map(tool => {
        const at = placed[tool.key] ?? free();
        taken.push(at);
        return { kind: 'tool', tool, x: at.x, y: at.y, box: at.box };
    });
    const boxOf = (leaf) => leaf.kind === 'link' ? leaf.link.box : leaf.box;
    const leaves = [...links, ...tools];
    const boxes = Workspace.getHomeBoxes()
        .map(box => ({ kind: 'box', box, members: leaves.filter(l => boxOf(l) === box.id) }))
        .filter(b => b.members.length > 0);
    return [...leaves.filter(l => boxOf(l) === null), ...boxes];
}
/** How the workspace doc names it. */
export function refOf(item) {
    switch (item.kind) {
        case 'link': return { kind: 'link', id: item.link.id };
        case 'tool': return { kind: 'tool', key: item.tool.key };
        case 'box': return { kind: 'box', id: item.box.id };
    }
}
/** One string per item, for the DOM and for sets. */
export function keyOf(item) {
    const ref = refOf(item);
    return ref.kind + ':' + (ref.kind === 'tool' ? ref.key : ref.id);
}
/** Where it stands on the desktop (for something in a box: where it stood before). */
export function placeOf(item) {
    switch (item.kind) {
        case 'link': return { x: item.link.x, y: item.link.y };
        case 'tool': return { x: item.x, y: item.y };
        case 'box': return { x: item.box.x, y: item.box.y };
    }
}
export function labelOf(item) {
    switch (item.kind) {
        case 'link': return item.link.label ?? basename(item.link.path);
        case 'tool': return item.tool.label;
        case 'box': return item.box.name;
    }
}
// ---------------------------------------------------------------------------
// Drawing
// ---------------------------------------------------------------------------
/** The icon: its art and its label. home.ts places it and gives it its behaviour. */
export function icon(item) {
    const el = document.createElement('div');
    el.className = 'hlink-icon';
    el.dataset.key = keyOf(item);
    el.title = titleOf(item);
    el.appendChild(art(item, true));
    const label = document.createElement('span');
    label.className = 'hlink-label';
    label.textContent = labelOf(item);
    el.appendChild(label);
    return el;
}
/** `pictures`: show an image or video itself (not for the small icons on a box). */
function art(item, pictures) {
    switch (item.kind) {
        case 'tool': return toolArt(item.tool.icon);
        case 'link': {
            const { link } = item;
            return fileArt({
                name: basename(link.path), mime: link.mime, isDir: isFolder(link),
                thumbnail: pictures
                    ? (link.mime.startsWith('image/') ? '/thumbnail' : '/serve') + '?file=' + encodeURIComponent(link.clientPath) + '&target=' + encodeURIComponent(link.targetId)
                    : undefined,
            });
        }
        case 'box': {
            // A tile showing the first few things inside, small (see "Home boxes" in style-desktop.css).
            const tile = document.createElement('div');
            tile.className = 'file-art';
            tile.dataset.art = 'box';
            tile.append(...item.members.slice(0, 4).map(m => art(m, false)));
            return tile;
        }
    }
}
function titleOf(item) {
    switch (item.kind) {
        case 'tool': return item.tool.label;
        case 'box': return `${item.box.name} (${item.members.map(labelOf).join(', ')})`;
        case 'link': {
            // The full name on hover (the label may be cut short, or renamed).
            const name = basename(item.link.path);
            return item.link.label && item.link.label !== name ? `${item.link.label} (${name})` : name;
        }
    }
}
/** A link opens as its file does in storage. */
export function openLink(lnk) {
    if (isFolder(lnk)) {
        goToSource(lnk);
        return;
    }
    if (lnk.mime.startsWith('image/') || lnk.mime.startsWith('video/') || lnk.mime.startsWith('audio/')) {
        new Viewer({ path: lnk.clientPath, mime: lnk.mime, targetId: lnk.targetId }).show();
        return;
    }
    if (lnk.mime === 'application/pdf') {
        window.open(`/serve?file=${encodeURIComponent(lnk.clientPath)}&target=${encodeURIComponent(lnk.targetId)}`, '_blank');
        return;
    }
    Editor.open({ targetId: lnk.targetId, path: lnk.clientPath, name: lnk.label ?? basename(lnk.path) });
}
/** Go to where the file is, in its storage (no viewer). */
export function goToSource(lnk) {
    const tab = findTargetTab(lnk.targetId);
    if (!tab)
        return;
    const targetDir = lnk.mime === 'inode/directory' ? lnk.clientPath : dirPath(lnk.clientPath);
    const doCD = () => fireHtmxGet('/cd?dir=' + encodeURIComponent(targetDir));
    if (tab.classList.contains('current-target')) {
        doCD();
    }
    else {
        // Once the page is on that target (client.ts has noted it by then): any
        // other swap settling first would send the cd to the target being left.
        document.body.addEventListener('noodleos:targetChanged', doCD, { once: true });
        htmx.trigger(tab, 'click');
    }
}
// ---------------------------------------------------------------------------
// Helpers
// ---------------------------------------------------------------------------
function findTargetTab(targetId) {
    for (const tab of document.querySelectorAll('.target-tab')) {
        const hxGet = tab.getAttribute('hx-get') ?? '';
        const tid = new URLSearchParams(hxGet.split('?')[1] ?? '').get('target');
        if (tid === targetId)
            return tab;
    }
    return null;
}
function fireHtmxGet(url) {
    const el = document.createElement('div');
    el.setAttribute('hx-get', url);
    el.setAttribute('hx-swap', 'none');
    document.body.appendChild(el);
    htmx.process(el);
    htmx.trigger(el, 'click');
    requestAnimationFrame(() => el.remove());
}
function dirPath(clientPath) {
    const parts = clientPath.split('/').filter(Boolean);
    parts.pop();
    return '/' + parts.join('/');
}
/** A link's `icon` is the file type it was pinned with ('dir' for a folder; see HLinkFields). */
function isFolder(lnk) {
    return lnk.icon === 'dir' || lnk.icon.includes('folder') || lnk.mime === 'inode/directory';
}
export function basename(path) {
    return path.split('/').filter(Boolean).pop() ?? path;
}
