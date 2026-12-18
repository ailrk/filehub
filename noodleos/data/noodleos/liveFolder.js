/*
 * The folder on screen follows the folder as it is: when the server says it
 * changed (the FolderChanged notice: someone else changed it, here or
 * behind noodleOS's back), it's shown again, where it was scrolled to.
 *
 * Not under someone's hands: while they're typing in the view, have a menu
 * or a dialog open, or are looking at a search, it waits. And not twice: a
 * page that was shown the folder a moment ago (it made the change itself,
 * or just went there) has what the notice is about.
 */
import * as Client from './client.js';
/** Changes close together are shown once. */
const SETTLE_MS = 300;
/** How long before looking again whether the person is done. */
const WAIT_MS = 1000;
/** A notice this soon after the view was shown is about what's on screen. */
const JUST_SHOWN_MS = 1000;
let timer = 0;
let shownAt = 0;
/** Note whenever the view is drawn. */
export function init() {
    const drawn = (e) => {
        const el = e.detail?.target;
        if (el?.id === 'view' || el?.id === 'index' || el?.querySelector?.('#view'))
            shownAt = Date.now();
    };
    document.body.addEventListener('htmx:afterSwap', drawn);
    document.body.addEventListener('htmx:oobAfterSwap', drawn);
}
/** The folder this page shows on `targetId` changed. */
export function changed(targetId) {
    if (targetId !== Client.getCurrentTargetId())
        return;
    if (Date.now() - shownAt < JUST_SHOWN_MS)
        return;
    window.clearTimeout(timer);
    timer = window.setTimeout(show, SETTLE_MS);
}
function show() {
    if (busy()) {
        timer = window.setTimeout(show, WAIT_MS);
        return;
    }
    const top = document.getElementById('view')?.scrollTop ?? 0;
    void htmx.ajax('GET', '/view', { target: 'body', swap: 'none' }).then(() => {
        const view = document.getElementById('view');
        if (view)
            view.scrollTop = top;
    });
}
function busy() {
    const view = document.getElementById('view');
    const typing = document.activeElement instanceof HTMLElement
        && view?.contains(document.activeElement)
        && document.activeElement.matches('input, textarea, [contenteditable]');
    const searching = (document.querySelector('#search-bar input')?.value ?? '') !== '';
    return !!typing || searching
        || document.getElementById('contextmenu') !== null
        || document.querySelector('.modal') !== null
        || document.querySelector('.dragging') !== null;
}
