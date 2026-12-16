/*
 * Thumbnail loader. The browser starts lazy images roughly in document order,
 * and a started request holds one of its few connections even after the image
 * scrolls away. Here only thumbnails near the viewport load, a few at a time,
 * closest to the viewport centre first; one that scrolls away before it
 * finishes is cancelled.
 */
const MAX_IN_FLIGHT = 6;
const visible = new Set();
const inFlight = new Map();
let observer = null;
/** For thumbnails outside #view's scrolling, e.g. on the Home desktop (position: fixed). */
let viewportObserver = null;
/** Start watching the not-yet-loaded thumbnails, e.g. after the table was swapped or Home drawn. */
export function scan() {
    // Root on the scroll container: margins only extend the root, and #view is
    // replaced when the index is swapped.
    const root = document.getElementById('view');
    if (observer?.root !== root) {
        observer?.disconnect();
        observer = new IntersectionObserver(onIntersect, { root, rootMargin: '300px 0px' });
    }
    viewportObserver ??= new IntersectionObserver(onIntersect);
    for (const el of [...visible, ...inFlight.keys()]) {
        if (!el.isConnected) {
            cancel(el);
            forget(el);
        }
    }
    document.querySelectorAll('[data-src]:not([src])').forEach(el => (el.closest('#home-canvas') ? viewportObserver : observer).observe(el));
}
function onIntersect(entries) {
    for (const { target, isIntersecting } of entries) {
        const el = target;
        if (isIntersecting) {
            visible.add(el);
        }
        else {
            visible.delete(el);
            if (inFlight.has(el))
                cancel(el);
        }
    }
    pump();
}
function pump() {
    const centre = window.innerHeight / 2;
    const distance = (el) => {
        const r = el.getBoundingClientRect();
        return Math.abs(r.top + r.height / 2 - centre);
    };
    const waiting = [...visible].filter(el => !inFlight.has(el)).sort((a, b) => distance(a) - distance(b));
    for (const el of waiting) {
        if (inFlight.size >= MAX_IN_FLIGHT)
            break;
        start(el);
    }
}
function start(el) {
    const ctl = new AbortController();
    inFlight.set(el, ctl);
    const done = () => { forget(el); pump(); };
    el.addEventListener(el instanceof HTMLVideoElement ? 'loadeddata' : 'load', done, { signal: ctl.signal });
    el.addEventListener('error', done, { signal: ctl.signal });
    el.src = el.dataset.src;
}
/** Drop the request; the thumbnail loads again when it comes back into view. */
function cancel(el) {
    inFlight.get(el)?.abort();
    inFlight.delete(el);
    el.removeAttribute('src');
    if (el instanceof HTMLVideoElement)
        el.load();
}
function forget(el) {
    inFlight.get(el)?.abort();
    inFlight.delete(el);
    visible.delete(el);
    observer?.unobserve(el);
    viewportObserver?.unobserve(el);
}
