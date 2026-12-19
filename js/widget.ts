import { tr } from './i18n.js';
import { uid } from './uid.js';
import { Rational } from './def';

// ---------------------------------------------------------------------------
// Modal
// ---------------------------------------------------------------------------

export function registerModal() {
  document.addEventListener('click', onModalClick, { capture: true });
  document.addEventListener('Close', onModalClose as EventListener, { capture: true });
}

function onModalClick(e: MouseEvent) {
  const target = e.target as Element;
  if (target.closest('[data-close-modal]') || target.closest('.modal-underlay')) {
    const modal = target.closest<HTMLElement>('.modal');
    if (modal) {
      e.stopPropagation();
      closeModal(modal);
    }
  }
}

function onModalClose(e: Event) {
  const target = e.target as Element;
  const modal = target.matches('.modal')
    ? (target as HTMLElement)
    : target.closest<HTMLElement>('.modal');
  if (modal) closeModal(modal);
}

export function closeModal(modal: HTMLElement) {
  if (modal.classList.contains('closing')) return;
  modal.classList.add('closing');
  modal.addEventListener('animationend', () => {
    modal.dispatchEvent(new CustomEvent('noodleos:modalclosed', { bubbles: false }));
    modal.remove();
  }, { once: true });
}

export function makeModal(id: string): HTMLElement {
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

export function appendModal(modal: HTMLElement): void {
  document.getElementById('index')?.appendChild(modal);
}

export function esc(s: string): string {
  return s.replace(/&/g, '&amp;').replace(/</g, '&lt;').replace(/>/g, '&gt;').replace(/"/g, '&quot;');
}

export function formatDate(iso: string): string {
  if (!iso) return '-';
  try {
    const d = new Date(iso);
    const pad = (n: number) => String(n).padStart(2, '0');
    return `${d.getFullYear()}-${pad(d.getMonth() + 1)}-${pad(d.getDate())} ${pad(d.getHours())}:${pad(d.getMinutes())}`;
  } catch {
    return iso;
  }
}

export function toReadableSize(bytes: number): string {
  if (bytes === 0) return '0 B';
  const units = ['B', 'KB', 'MB', 'GB', 'TB'];
  const i = Math.min(Math.floor(Math.log2(bytes) / 10), units.length - 1);
  const val = bytes / Math.pow(1024, i);
  return (val < 10 ? val.toFixed(1) : Math.round(val).toString()) + ' ' + units[i];
}

// ---------------------------------------------------------------------------
// Balloon
// ---------------------------------------------------------------------------

export type Message
  = { kind: 'ErrorMsg';      msg: string; duration: number; }
  | { kind: 'ProgressedMsg'; taskId: number; msg: string; progress: Rational; }
  | { kind: 'InfoMsg';       msg: string; duration: number; }

const longLivedBalloons: Map<number, HTMLElement> = new Map();

export function pushBalloon(message: Message) {
  switch (message.kind) {
    case 'ErrorMsg':      pushErrorMsgBalloon(message.msg, message.duration);               break;
    case 'ProgressedMsg': pushProgressBarBalloon(message.msg, message.taskId, message.progress); break;
    case 'InfoMsg':       pushInfoMsgBalloon(message.msg, message.duration);                break;
  }
}

function pushErrorMsgBalloon(message: string, duration = 3000) {
  const container = document.getElementById('balloon-container')!;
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

function pushInfoMsgBalloon(message: string, duration = 3000) {
  const container = document.getElementById('balloon-container')!;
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

function pushProgressBarBalloon(message: string, taskId: number, progress: Rational) {
  const { numerator, denominator } = progress;
  const percent = Math.min(100, Math.max(0, (numerator / denominator) * 100));

  if (longLivedBalloons.get(taskId)) {
    const balloon = document.getElementById(`progress-balloon-${taskId}`);
    if (balloon === null) { deleteLongLivedBalloon(taskId); return; }
    balloon.innerHTML = `
      <span>${message}</span>
      <div class="progress-container"><div class="progress-bar"></div></div>`;
    (balloon.querySelector('.progress-bar') as HTMLElement).style.width = `${percent}%`;
    if (numerator / denominator === 1) {
      setTimeout(() => {
        balloon.style.opacity = '0';
        balloon.style.transition = 'opacity 1s';
        setTimeout(() => deleteLongLivedBalloon(taskId), 1100);
      }, 500);
    }
  } else {
    if (numerator / denominator === 1) return;
    const container = document.getElementById('balloon-container')!;
    const balloon = document.createElement('div');
    balloon.classList.add('balloon', 'balloon-progress-msg');
    balloon.id = `progress-balloon-${taskId}`;
    balloon.innerHTML = `
      <span>${message}</span>
      <div class="progress-container"><div class="progress-bar"></div></div>`;
    (balloon.querySelector('.progress-bar') as HTMLElement).style.width = `${percent}%`;
    container.appendChild(balloon);
    longLivedBalloons.set(taskId, balloon);
  }
}

export function deleteLongLivedBalloon(id: number): number {
  const balloon = longLivedBalloons.get(id);
  if (balloon) { balloon.remove(); longLivedBalloons.delete(id); }
  return longLivedBalloons.size;
}

// ---------------------------------------------------------------------------
// Window keyboard relay
// Forwards document keydown to the focused .noodleos-window as noodleos:keydown.
// Skipped when focus is on an interactive element (input, textarea, etc.)
// so typing in forms is never intercepted.
// ---------------------------------------------------------------------------

document.addEventListener('keydown', (e: KeyboardEvent) => {
  const active = document.activeElement as Element | null;
  if (!active) return;
  const tag = (active as HTMLElement).tagName;
  if (tag === 'INPUT' || tag === 'TEXTAREA' || tag === 'SELECT' ||
      (active as HTMLElement).isContentEditable) return;
  const win = active.closest<HTMLElement>('.noodleos-window');
  if (!win) return;
  win.dispatchEvent(new CustomEvent<KeyboardEvent>('noodleos:keydown', {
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

let _front: HTMLElement | null = null;

function stackOnTop(el: HTMLElement) {
  _topZ = Math.min(_topZ + Z_BAND, Z_WIN_MAX);
  el.style.zIndex = String(_topZ);
  el.dispatchEvent(new CustomEvent('noodleos:windowmoved'));
}

function bringToFront(el: HTMLElement) {
  _front = el;
  el.focus({ preventScroll: true });
  stackOnTop(el);
}

/**
 * Put a window just behind the one in front, and leave the focus where it is:
 * for windows that appear without the person asking (someone else opened it).
 */
function placeBehindFront(el: HTMLElement) {
  stackOnTop(el);
  if (_front?.isConnected && _front !== el) stackOnTop(_front);
}

/** A small icon at the start of the titlebar, with a tooltip. */
export interface WindowBadge {
  icon: string;          // boxicons class, e.g. 'bx-cloud'
  label: string;         // tooltip and accessible name
  tone?: 'normal' | 'warning' | 'live';
}

export interface WindowHandle {
  readonly id: string;
  readonly root: HTMLElement;
  readonly body: HTMLElement;
  onFocus?:    () => void;
  onMinimize?: () => void;
  onClose?:    () => void;
  /** A tool's window that's open was asked for again, at somewhere in it (see launchTool). */
  onLaunch?:   (at: unknown) => void;
  show(): void;
  close(): void;
  minimize(): void;
  /** Un-minimise. In front and focused, unless `background`. */
  restore(background?: boolean): void;
  /** Show a badge in the titlebar, or remove it with null. */
  setBadge(badge: WindowBadge | null): void;
}

export interface WindowOptions {
  id?:        string;
  title?:     string;
  width?:     number;
  height?:    number;
  x?:         number;
  y?:         number;
  container?: HTMLElement;
  transient?: boolean;
  /** Shown behind the window in front, without taking the focus. */
  background?: boolean;
}

export function createWindow(opts: WindowOptions = {}): WindowHandle {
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

  type SavedGeom = { left: string; top: string; width: string; height: string };
  let saved: SavedGeom | null = null;

  const maxBtn = document.createElement('button');
  maxBtn.className = 'noodleos-window-btn';
  maxBtn.setAttribute('aria-label', tr('Maximize'));
  maxBtn.innerHTML = `<i class="bx bx-expand"></i>`;
  maxBtn.addEventListener('click', () => {
    const isMax = win.classList.toggle('noodleos-window-maximized');
    const icon  = maxBtn.querySelector('i')!;
    if (isMax) {
      saved = { left: win.style.left, top: win.style.top,
                width: win.style.width, height: win.style.height };
      icon.className = 'bx bx-collapse';
    } else {
      if (saved) {
        win.style.left = saved.left; win.style.top  = saved.top;
        win.style.width = saved.width; win.style.height = saved.height;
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
  let handle!: WindowHandle;

  win.addEventListener('mousedown', () => {
    bringToFront(win);
    handle.onFocus?.();
  }, { capture: true });

  titlebar.addEventListener('mousedown', (e: MouseEvent) => {
    if ((e.target as Element).closest('button')) return;
    if (win.classList.contains('noodleos-window-maximized')) return;
    e.preventDefault();

    const ox = e.clientX - win.offsetLeft;
    const oy = e.clientY - win.offsetTop;

    const onMove = (ev: MouseEvent) => {
      win.style.left = (ev.clientX - ox) + 'px';
      win.style.top  = (ev.clientY - oy) + 'px';
      win.dispatchEvent(new CustomEvent('noodleos:windowmoved'));
    };
    const onUp = () => {
      document.removeEventListener('mousemove', onMove);
      document.removeEventListener('mouseup',   onUp);
      win.dispatchEvent(new CustomEvent('noodleos:windowdragend'));
    };
    document.addEventListener('mousemove', onMove);
    document.addEventListener('mouseup',   onUp);
  });

  handle = {
    id, root: win, body,

    show() {
      if (opts.width)  win.style.width  = opts.width  + 'px';
      if (opts.height) win.style.height = opts.height + 'px';

      win.style.visibility = 'hidden';
      (opts.container ?? document.body).appendChild(win);
      if (opts.x != null && opts.y != null) {
        win.style.left = opts.x + 'px';
        win.style.top  = opts.y + 'px';
      } else {
        const w = win.offsetWidth;
        const h = win.offsetHeight;
        win.style.left = Math.round((window.innerWidth  - w) / 2) + 'px';
        win.style.top  = Math.round((window.innerHeight - h) / 2) + 'px';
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
      if (win.style.display === 'none') { win.remove(); handle.onClose?.(); return; }
      win.classList.add('noodleos-window-closing');
      win.addEventListener('animationend', () => { win.remove(); handle.onClose?.(); }, { once: true });
    },

    minimize() { win.style.display = 'none'; handle.onMinimize?.(); },

    setBadge(badge) {
      badgeEl.hidden = badge === null;
      if (!badge) return;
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

  function raise(background: boolean) {
    if (background) { placeBehindFront(win); return; }
    bringToFront(win);
    handle.onFocus?.();
  }

  return handle;
}

// ---------------------------------------------------------------------------
// Tabs
// ---------------------------------------------------------------------------

export interface Tab {
  label: string;
  content: HTMLElement;
}

export function makeTabs(tabs: Tab[]): HTMLElement {
  const root = document.createElement('div');
  root.className = 'tab-root';

  const bar = document.createElement('div');
  bar.className = 'tab-bar';

  const panels = document.createElement('div');
  panels.className = 'tab-panels';

  const btns: HTMLButtonElement[] = [];

  tabs.forEach((tab, i) => {
    const btn = document.createElement('button');
    btn.className = 'tab-btn' + (i === 0 ? ' tab-btn--active' : '');
    btn.textContent = tab.label;
    bar.appendChild(btn);
    btns.push(btn);

    tab.content.classList.add('tab-panel');
    if (i !== 0) tab.content.classList.add('tab-panel--hidden');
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
