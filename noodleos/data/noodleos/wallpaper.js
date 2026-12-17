/*
 * Wallpaper: a picture behind the Home desktop, chosen in Settings.
 *
 * It belongs to this browser only: the image is kept in IndexedDB (its own
 * database, so it never touches the synced workspace doc), and other browsers
 * and devices keep their own. Tabs of this browser follow a change at once
 * (BroadcastChannel).
 *
 * The page shows it through CSS: --wallpaper on the root (an image URL), and
 * the class .has-wallpaper while one is set (see "Wallpaper" in style-desktop.css).
 */
import { pushBalloon } from './widget.js';
const DB_NAME = 'noodleos-wallpaper';
const STORE = 'images';
const KEY = 'home';
const MAX_BYTES = 25 * 1024 * 1024;
const channel = typeof BroadcastChannel !== 'undefined' ? new BroadcastChannel(DB_NAME) : null;
let currentUrl = null;
/** Show the saved wallpaper, follow changes from other tabs, and wire the Settings controls. */
export function init() {
    void apply();
    channel?.addEventListener('message', () => void apply());
    document.addEventListener('change', e => {
        const input = e.target;
        if (input.id !== 'wallpaper-input' || !input.files?.[0])
            return;
        void choose(input.files[0]);
        input.value = ''; // choosing the same file again still counts
    });
    document.addEventListener('click', e => {
        if (e.target.closest('[data-action="wallpaper-remove"]'))
            void remove();
    });
}
async function choose(file) {
    if (!file.type.startsWith('image/')) {
        pushBalloon({ kind: 'ErrorMsg', msg: `"${file.name}" isn't an image.`, duration: 4000 });
        return;
    }
    if (file.size > MAX_BYTES) {
        pushBalloon({ kind: 'ErrorMsg', msg: `"${file.name}" is too large for a wallpaper (25 MB at most).`, duration: 4000 });
        return;
    }
    await write(file);
    await apply();
    channel?.postMessage('changed');
}
async function remove() {
    await write(null);
    await apply();
    channel?.postMessage('changed');
}
/** Put the saved image (or none) on the page. */
async function apply() {
    const blob = await read().catch(() => null);
    if (currentUrl)
        URL.revokeObjectURL(currentUrl);
    currentUrl = blob ? URL.createObjectURL(blob) : null;
    const root = document.documentElement;
    if (currentUrl)
        root.style.setProperty('--wallpaper', `url("${currentUrl}")`);
    else
        root.style.removeProperty('--wallpaper');
    root.classList.toggle('has-wallpaper', !!currentUrl);
}
// ---------------------------------------------------------------------------
// IndexedDB
// ---------------------------------------------------------------------------
function open() {
    return new Promise((resolve, reject) => {
        const req = indexedDB.open(DB_NAME, 1);
        req.onupgradeneeded = () => req.result.createObjectStore(STORE);
        req.onsuccess = () => resolve(req.result);
        req.onerror = () => reject(req.error);
    });
}
async function read() {
    const db = await open();
    return new Promise((resolve, reject) => {
        const req = db.transaction(STORE).objectStore(STORE).get(KEY);
        req.onsuccess = () => resolve(req.result instanceof Blob ? req.result : null);
        req.onerror = () => reject(req.error);
    });
}
async function write(blob) {
    const db = await open();
    return new Promise((resolve, reject) => {
        const tx = db.transaction(STORE, 'readwrite');
        const store = tx.objectStore(STORE);
        if (blob)
            store.put(blob, KEY);
        else
            store.delete(KEY);
        tx.oncomplete = () => resolve();
        tx.onerror = () => reject(tx.error);
    });
}
