import { tr } from './i18n.js';
import { uid } from './uid.js';
// ---------------------------------------------------------------------------
// Modal
// ---------------------------------------------------------------------------
export function registerModal() {
    document.addEventListener('click', onModalClick, { capture: true });
    document.addEventListener('Close', onModalClose, { capture: true });
}
function onModalClick(e) {
    const target = e.target;
    if (target.closest('[data-close-modal]') || target.closest('.modal-underlay')) {
        const modal = target.closest('.modal');
        if (modal) {
            e.stopPropagation();
            closeModal(modal);
        }
    }
}
function onModalClose(e) {
    const target = e.target;
    const modal = target.matches('.modal')
        ? target
        : target.closest('.modal');
    if (modal)
        closeModal(modal);
}
export function closeModal(modal) {
    if (modal.classList.contains('closing'))
        return;
    modal.classList.add('closing');
    modal.addEventListener('animationend', () => {
        modal.dispatchEvent(new CustomEvent('noodleos:modalclosed', { bubbles: false }));
        modal.remove();
    }, { once: true });
}
export function makeModal(id) {
    const wrap = document.createElement('div');
    wrap.className = 'modal';
    const underlay = document.createElement('div');
    underlay.className = 'modal-underlay';
    const content = document.createElement('div');
    content.className = 'modal-content';
    content.id = id;
    wrap.appendChild(underlay);
    wrap.appendChild(content);
    return wrap;
}
export function appendModal(modal) {
    document.getElementById('index')?.appendChild(modal);
}
export function esc(s) {
    return s.replace(/&/g, '&amp;').replace(/</g, '&lt;').replace(/>/g, '&gt;').replace(/"/g, '&quot;');
}
export function formatDate(iso) {
    if (!iso)
        return '-';
    try {
        const d = new Date(iso);
        const pad = (n) => String(n).padStart(2, '0');
        return `${d.getFullYear()}-${pad(d.getMonth() + 1)}-${pad(d.getDate())} ${pad(d.getHours())}:${pad(d.getMinutes())}`;
    }
    catch {
        return iso;
    }
}
export function toReadableSize(bytes) {
    if (bytes === 0)
        return '0 B';
    const units = ['B', 'KB', 'MB', 'GB', 'TB'];
    const i = Math.min(Math.floor(Math.log2(bytes) / 10), units.length - 1);
    const val = bytes / Math.pow(1024, i);
    return (val < 10 ? val.toFixed(1) : Math.round(val).toString()) + ' ' + units[i];
}
const longLivedBalloons = new Map();
export function pushBalloon(message) {
    switch (message.kind) {
        case 'ErrorMsg':
            pushErrorMsgBalloon(message.msg, message.duration);
            break;
        case 'ProgressedMsg':
            pushProgressBarBalloon(message.msg, message.taskId, message.progress);
            break;
        case 'InfoMsg':
            pushInfoMsgBalloon(message.msg, message.duration);
            break;
    }
}
function pushErrorMsgBalloon(message, duration = 3000) {
    const container = document.getElementById('balloon-container');
    const balloon = document.createElement('div');
    balloon.classList.add('balloon', 'balloon-err-msg');
    balloon.innerHTML = `<i class="bx bx-error-circle"></i> ${message}`;
    container.appendChild(balloon);
    setTimeout(() => {
        balloon.style.opacity = '0';
        balloon.style.transition = 'opacity 0.5s';
        setTimeout(() => balloon.remove(), 500);
    }, duration);
}
function pushInfoMsgBalloon(message, duration = 3000) {
    const container = document.getElementById('balloon-container');
    const balloon = document.createElement('div');
    balloon.classList.add('balloon', 'balloon-info-msg');
    balloon.innerHTML = `<i class="bx bx-check-circle"></i> ${message}`;
    container.appendChild(balloon);
    setTimeout(() => {
        balloon.style.opacity = '0';
        balloon.style.transition = 'opacity 0.5s';
        setTimeout(() => balloon.remove(), 500);
    }, duration);
}
function pushProgressBarBalloon(message, taskId, progress) {
    const { numerator, denominator } = progress;
    const percent = Math.min(100, Math.max(0, (numerator / denominator) * 100));
    if (longLivedBalloons.get(taskId)) {
        const balloon = document.getElementById(`progress-balloon-${taskId}`);
        if (balloon === null) {
            deleteLongLivedBalloon(taskId);
            return;
        }
        balloon.innerHTML = `
      <span>${message}</span>
      <div class="progress-container"><div class="progress-bar"></div></div>`;
        balloon.querySelector('.progress-bar').style.width = `${percent}%`;
        if (numerator / denominator === 1) {
            setTimeout(() => {
                balloon.style.opacity = '0';
                balloon.style.transition = 'opacity 1s';
                setTimeout(() => deleteLongLivedBalloon(taskId), 1100);
            }, 500);
        }
    }
    else {
        if (numerator / denominator === 1)
            return;
        const container = document.getElementById('balloon-container');
        const balloon = document.createElement('div');
        balloon.classList.add('balloon', 'balloon-progress-msg');
        balloon.id = `progress-balloon-${taskId}`;
        balloon.innerHTML = `
      <span>${message}</span>
      <div class="progress-container"><div class="progress-bar"></div></div>`;
        balloon.querySelector('.progress-bar').style.width = `${percent}%`;
        container.appendChild(balloon);
        longLivedBalloons.set(taskId, balloon);
    }
}
export function deleteLongLivedBalloon(id) {
    const balloon = longLivedBalloons.get(id);
    if (balloon) {
        balloon.remove();
        longLivedBalloons.delete(id);
    }
    return longLivedBalloons.size;
}
// ---------------------------------------------------------------------------
// Window keyboard relay
// Forwards document keydown to the focused .noodleos-window as noodleos:keydown.
// Skipped when focus is on an interactive element (input, textarea, etc.)
// so typing in forms is never intercepted.
// ---------------------------------------------------------------------------
document.addEventListener('keydown', (e) => {
    const active = document.activeElement;
    if (!active)
        return;
    const tag = active.tagName;
    if (tag === 'INPUT' || tag === 'TEXTAREA' || tag === 'SELECT' ||
        active.isContentEditable)
        return;
    const win = active.closest('.noodleos-window');
    if (!win)
        return;
    win.dispatchEvent(new CustomEvent('noodleos:keydown', {
        detail: e,
        bubbles: false,
    }));
}, { capture: true });
// ---------------------------------------------------------------------------
// Window
// ---------------------------------------------------------------------------
let _topZ = 800;
const Z_BAND = 10; // each window occupies +0 (body) and +1 (per-window overlays)
const Z_WIN_MAX = 4900; // must stay below Z_MODAL in CSS
let _front = null;
function stackOnTop(el) {
    _topZ = Math.min(_topZ + Z_BAND, Z_WIN_MAX);
    el.style.zIndex = String(_topZ);
    el.dispatchEvent(new CustomEvent('noodleos:windowmoved'));
}
function bringToFront(el) {
    _front = el;
    el.focus({ preventScroll: true });
    stackOnTop(el);
}
/**
 * Put a window just behind the one in front, and leave the focus where it is:
 * for windows that appear without the person asking (someone else opened it).
 */
function placeBehindFront(el) {
    stackOnTop(el);
    if (_front?.isConnected && _front !== el)
        stackOnTop(_front);
}
export function createWindow(opts = {}) {
    const id = opts.id ?? uid();
    const win = document.createElement('div');
    win.className = 'noodleos-window';
    win.setAttribute('tabindex', '-1');
    const titlebar = document.createElement('div');
    titlebar.className = 'noodleos-window-titlebar';
    const badgeEl = document.createElement('span');
    badgeEl.className = 'noodleos-window-badge';
    badgeEl.hidden = true;
    const titleEl = document.createElement('span');
    titleEl.className = 'noodleos-window-title';
    titleEl.textContent = opts.title ?? '';
    const controls = document.createElement('div');
    controls.className = 'noodleos-window-controls';
    const minBtn = document.createElement('button');
    minBtn.className = 'noodleos-window-btn';
    minBtn.setAttribute('aria-label', tr('Minimize'));
    minBtn.innerHTML = `<i class="bx bx-minus"></i>`;
    minBtn.addEventListener('click', () => handle.minimize());
    let saved = null;
    const maxBtn = document.createElement('button');
    maxBtn.className = 'noodleos-window-btn';
    maxBtn.setAttribute('aria-label', tr('Maximize'));
    maxBtn.innerHTML = `<i class="bx bx-expand"></i>`;
    maxBtn.addEventListener('click', () => {
        const isMax = win.classList.toggle('noodleos-window-maximized');
        const icon = maxBtn.querySelector('i');
        if (isMax) {
            saved = { left: win.style.left, top: win.style.top,
                width: win.style.width, height: win.style.height };
            icon.className = 'bx bx-collapse';
        }
        else {
            if (saved) {
                win.style.left = saved.left;
                win.style.top = saved.top;
                win.style.width = saved.width;
                win.style.height = saved.height;
            }
            icon.className = 'bx bx-expand';
        }
    });
    const closeBtn = document.createElement('button');
    closeBtn.className = 'noodleos-window-btn';
    closeBtn.setAttribute('aria-label', tr('Close'));
    closeBtn.innerHTML = `<i class="bx bx-x"></i>`;
    closeBtn.addEventListener('click', () => handle.close());
    controls.appendChild(minBtn);
    controls.appendChild(maxBtn);
    controls.appendChild(closeBtn);
    titlebar.appendChild(badgeEl);
    titlebar.appendChild(titleEl);
    titlebar.appendChild(controls);
    const body = document.createElement('div');
    body.className = 'noodleos-window-body';
    win.appendChild(titlebar);
    win.appendChild(body);
    /* Declare handle early so event listeners can reference it safely.
     * All listeners fire asynchronously so handle is always assigned by then. */
    let handle;
    win.addEventListener('mousedown', () => {
        bringToFront(win);
        handle.onFocus?.();
    }, { capture: true });
    titlebar.addEventListener('mousedown', (e) => {
        if (e.target.closest('button'))
            return;
        if (win.classList.contains('noodleos-window-maximized'))
            return;
        e.preventDefault();
        const ox = e.clientX - win.offsetLeft;
        const oy = e.clientY - win.offsetTop;
        const onMove = (ev) => {
            win.style.left = (ev.clientX - ox) + 'px';
            win.style.top = (ev.clientY - oy) + 'px';
            win.dispatchEvent(new CustomEvent('noodleos:windowmoved'));
        };
        const onUp = () => {
            document.removeEventListener('mousemove', onMove);
            document.removeEventListener('mouseup', onUp);
            win.dispatchEvent(new CustomEvent('noodleos:windowdragend'));
        };
        document.addEventListener('mousemove', onMove);
        document.addEventListener('mouseup', onUp);
    });
    handle = {
        id, root: win, body,
        show() {
            if (opts.width)
                win.style.width = opts.width + 'px';
            if (opts.height)
                win.style.height = opts.height + 'px';
            win.style.visibility = 'hidden';
            (opts.container ?? document.body).appendChild(win);
            if (opts.x != null && opts.y != null) {
                win.style.left = opts.x + 'px';
                win.style.top = opts.y + 'px';
            }
            else {
                const w = win.offsetWidth;
                const h = win.offsetHeight;
                win.style.left = Math.round((window.innerWidth - w) / 2) + 'px';
                win.style.top = Math.round((window.innerHeight - h) / 2) + 'px';
            }
            win.style.visibility = '';
            raise(opts.background ?? false);
            win.dispatchEvent(new CustomEvent('noodleos:windowshown'));
            // zoomIn animation uses transform:scale which skews getBoundingClientRect;
            // fire again after animation so ports get the correct final rect.
            win.addEventListener('animationend', () => {
                win.dispatchEvent(new CustomEvent('noodleos:windowmoved'));
            }, { once: true });
        },
        close() {
            if (win.style.display === 'none') {
                win.remove();
                handle.onClose?.();
                return;
            }
            win.classList.add('noodleos-window-closing');
            win.addEventListener('animationend', () => { win.remove(); handle.onClose?.(); }, { once: true });
        },
        minimize() { win.style.display = 'none'; handle.onMinimize?.(); },
        setBadge(badge) {
            badgeEl.hidden = badge === null;
            if (!badge)
                return;
            badgeEl.innerHTML = `<i class="bx ${badge.icon}"></i>`;
            badgeEl.title = badge.label;
            badgeEl.setAttribute('aria-label', badge.label);
            badgeEl.dataset.tone = badge.tone ?? 'normal';
        },
        restore(background = false) {
            win.style.display = '';
            void win.offsetWidth; // force reflow so getBoundingClientRect is accurate when ports reposition
            raise(background);
        },
    };
    function raise(background) {
        if (background) {
            placeBehindFront(win);
            return;
        }
        bringToFront(win);
        handle.onFocus?.();
    }
    return handle;
}
export function makeTabs(tabs) {
    const root = document.createElement('div');
    root.className = 'tab-root';
    const bar = document.createElement('div');
    bar.className = 'tab-bar';
    const panels = document.createElement('div');
    panels.className = 'tab-panels';
    const btns = [];
    tabs.forEach((tab, i) => {
        const btn = document.createElement('button');
        btn.className = 'tab-btn' + (i === 0 ? ' tab-btn--active' : '');
        btn.textContent = tab.label;
        bar.appendChild(btn);
        btns.push(btn);
        tab.content.classList.add('tab-panel');
        if (i !== 0)
            tab.content.classList.add('tab-panel--hidden');
        panels.appendChild(tab.content);
        btn.addEventListener('click', () => {
            btns.forEach(b => b.classList.remove('tab-btn--active'));
            tabs.forEach(t => t.content.classList.add('tab-panel--hidden'));
            btn.classList.add('tab-btn--active');
            tab.content.classList.remove('tab-panel--hidden');
        });
    });
    root.appendChild(bar);
    root.appendChild(panels);
    return root;
}
