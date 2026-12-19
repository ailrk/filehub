import { tr } from './i18n.js';
import * as Client from './client.js';
const NAMESPACE = 'viewer';

const TEMPLATE = (
  `<div class="${NAMESPACE}-container" tabindex="-1" touch-action="none">`
    + `<div class="${NAMESPACE}-canvas"></div>`
    + `<div class="${NAMESPACE}-footer">`
      + `<div class="${NAMESPACE}-title"></div>`
      + `<div class="${NAMESPACE}-info"></div>`
      + `<div class="${NAMESPACE}-toolbar"></div>`
    + '</div>'
    + `<div class="${NAMESPACE}-tooltip" role="alert" aria-hidden="true"></div>`
    + `<div class="${NAMESPACE}-button" role="button"></div>`
    + `<div class="${NAMESPACE}-player"></div>`
  + '</div>'
)

const getUniqueID = ((id) => (() => {
  id += 1;
  return id;
}))(-1);


/**
 * What a viewer shows, and its synced state: everything needed to load the
 * file, in any tab, with no lookup and no request (see load()). It never
 * depends on what a particular tab has on screen.
 */
export interface ViewerLocation {
  path: string;      // the file's client path within its target
  mime: string;
  targetId: string;
}

/** Older name, still used by main.ts. */
export type ViewerSaveState = ViewerLocation;

export type WindowProvider = (title: string, winOpts?: { id?: string; x?: number; y?: number; width?: number; height?: number }) => {
  body: HTMLElement;
  root: HTMLElement;
  show(): void;
  close(): void;
  addCloseListener(cb: () => void): void;
  /** The viewer moved to another file: save it to the window's synced state. */
  updateState(s: ViewerLocation): void;
  /** Another tab or device moved this window's viewer: follow it. */
  onRemoteState(cb: (s: ViewerLocation) => void): void;
};

let _windowProvider: WindowProvider | undefined;

export function setWindowProvider(fn: WindowProvider): void {
  _windowProvider = fn;
}


type ViewerState =
  | "init"
  | "hiding"
  | "hidden"
  | "showing"
  | "shown"
  | "closing"
  | "closed";


function buildToolbar(toolbar: HTMLElement) {
  const list = document.createElement('ul');

  function add(c: string, content: string, isButton = true) {
    const t = document.createElement('li');
    if (isButton) t.setAttribute('role', 'button');
    t.innerHTML = content;
    t.classList.add(c);
    list.appendChild(t);
  }

  add(`${NAMESPACE}-rotate`, `<i class='bx bx-rotate-right'></i>`);
  add(`${NAMESPACE}-prev`,   `<i class='bx bxs-left-arrow'></i>`);
  add(`${NAMESPACE}-play`,   `<i class='bx bx-play'></i>`);
  add(`${NAMESPACE}-speed`,  `3s`, false);
  add(`${NAMESPACE}-next`,   `<i class='bx bxs-right-arrow'></i>`);
  add(`${NAMESPACE}-screen`, `<i class='bx bx-fullscreen'></i>`);

  toolbar.appendChild(list);
}

function isMedia(mime: string): boolean {
  return mime.startsWith('image') || mime.startsWith('video') || mime.startsWith('audio');
}

function mediaItems(): HTMLElement[] {
  return Array.from(document.querySelectorAll<HTMLElement>('#table .table-item'))
    .filter(el => el.dataset.ftype !== 'dir' && isMedia(el.dataset.mime ?? ''));
}

function serveUrl(loc: ViewerLocation): string {
  return `/serve?file=${loc.path}&target=${encodeURIComponent(loc.targetId)}`;
}


class Viewer {
  id: number;
  currentPath: string;
  currentContent?: HTMLElement;
  state: ViewerState = "init";
  rotation: number = 0;
  playing: boolean = false;
  playInterval: number = 3000;
  private playTimer?: number;
  private footerHideTimer?: number;
  private readonly onViewerMouseMove = () => {
    this.viewer.classList.remove('footer-hidden');
    this.scheduleFooterHide();
  };
  viewer: HTMLElement;
  title: HTMLElement;
  info: HTMLElement;
  navbar: HTMLElement;
  toolbar: HTMLElement;
  button: HTMLElement;
  canvas: HTMLElement;
  footer: HTMLElement;

  private _winHandle?: { body: HTMLElement; root: HTMLElement; close(): void };
  private _updateState?: (s: ViewerLocation) => void;
  private _pendingWinOpts?: { id?: string; x?: number; y?: number; width?: number; height?: number };

  private readonly _handleWindowKey = (e: Event) => {
    if (this.state === 'shown') this._handleKey((e as CustomEvent<KeyboardEvent>).detail);
  };

  location: ViewerLocation;

  constructor(location: ViewerLocation) {
    this.location = location;
    this.currentPath = location.path;
    this.id = getUniqueID();

    const template = document.createElement('div');
    template.innerHTML = TEMPLATE;
    this.viewer = template.querySelector(`.${NAMESPACE}-container`)!;
    this.title = this.viewer.querySelector(`.${NAMESPACE}-title`)!;
    this.info = this.viewer.querySelector(`.${NAMESPACE}-info`)!;
    this.toolbar = this.viewer.querySelector(`.${NAMESPACE}-toolbar`)!;
    this.navbar = this.viewer.querySelector(`.${NAMESPACE}-navbar`)!;
    this.button = this.viewer.querySelector(`.${NAMESPACE}-button`)!;
    this.canvas = this.viewer.querySelector(`.${NAMESPACE}-canvas`)!;
    this.footer = this.viewer.querySelector(`.${NAMESPACE}-footer`)!;
    this.viewer.id = `${NAMESPACE}${this.id}`;
    this.title.id = `${NAMESPACE}-title-${this.id}`;

    this.button.classList.add(`${NAMESPACE}-close`);
    this.button.innerHTML = `<i class='bx bx-x'></i>`;
    buildToolbar(this.toolbar);

    this.init();
  }

  /** Show the current file. Only the location is used: no lookup, no request. */
  load() {
    const { mime } = this.location;
    const url = serveUrl(this.location);

    let content: HTMLElement = document.createElement('div');
    content.innerHTML = tr('No content');

    this.info.textContent = '';

    if (mime.startsWith('image')) {
      const img = document.createElement('img');
      img.src = url;
      img.style.transform = `rotate(${this.rotation}deg)`;
      img.addEventListener('load', () => {
        this.info.textContent = `${img.naturalWidth} × ${img.naturalHeight}`;
      });
      content = img;

    } else if (mime.startsWith('video')) {
      const video = document.createElement('video');
      const source = document.createElement('source');
      video.setAttribute('controls', '');
      video.setAttribute('autoplay', '');
      video.setAttribute('loop', '');
      video.setAttribute('muted', '');
      video.setAttribute('playsinline', '');
      video.setAttribute('webkit-playsinline', '');
      source.src = url;
      source.type = mime;
      video.appendChild(source);
      content = video;

    } else if (mime.startsWith('audio')) {
      const audio = document.createElement('audio');
      const source = document.createElement('source');
      audio.setAttribute('controls', '');
      source.src = url;
      source.type = mime;
      audio.appendChild(source);
      content = audio;
    }

    this.canvas.innerHTML = '';
    this.canvas.appendChild(content);

    this.title.textContent = decodeURIComponent(this.location.path).split('/').pop() ?? '';

    content.classList.add('fade');
    this.currentContent = content;

    // Preload the neighbouring images, when this tab shows the folder.
    const sib = this.siblings();
    if (sib) {
      const start = Math.max(0, sib.idx - 20);
      const end   = Math.min(sib.items.length, sib.idx + 21);
      for (let j = start; j < end; j++) {
        if (j !== sib.idx && sib.items[j].mime.startsWith('image')) new Image().src = serveUrl(sib.items[j]);
      }
    }
  }

  rotate() {
    this.rotation = (this.rotation + 90) % 360;
    if (this.currentContent instanceof HTMLImageElement) {
      this.currentContent.style.transform = `rotate(${this.rotation}deg)`;
    }
    const btn = this.toolbar.querySelector(`.${NAMESPACE}-rotate`);
    btn?.classList.toggle('active', this.rotation !== 0);
  }

  toggleFullscreen() {
    if (!document.fullscreenElement) {
      this.viewer.requestFullscreen().catch(() => {});
    } else {
      document.exitFullscreen();
    }
  }

  play() {
    this.playing = true;
    this.playTimer = window.setInterval(() => this.advance(), this.playInterval);
    const icon = this.toolbar.querySelector<HTMLElement>(`.${NAMESPACE}-play i`);
    if (icon) icon.className = 'bx bx-pause';
    this.toolbar.querySelector(`.${NAMESPACE}-play`)?.classList.add('active');
  }

  pause() {
    this.playing = false;
    clearInterval(this.playTimer);
    this.playTimer = undefined;
    const icon = this.toolbar.querySelector<HTMLElement>(`.${NAMESPACE}-play i`);
    if (icon) icon.className = 'bx bx-play';
    this.toolbar.querySelector(`.${NAMESPACE}-play`)?.classList.remove('active');
  }

  togglePlay() {
    if (this.playing) this.pause();
    else this.play();
  }

  setPlayInterval(ms: number) {
    this.playInterval = Math.max(500, Math.min(10000, ms));
    const speedEl = this.toolbar.querySelector<HTMLElement>(`.${NAMESPACE}-speed`);
    if (speedEl) speedEl.textContent = formatInterval(this.playInterval);
    if (this.playing) {
      clearInterval(this.playTimer);
      this.playTimer = window.setInterval(() => this.advance(), this.playInterval);
    }
  }

  /**
   * The media files around the current one, for prev/next, autoplay and
   * preloading. They come from the file table this tab shows, but only when
   * it's the viewer's folder: the same target, with the current file in it.
   * Otherwise there are none and those features quietly do nothing; nothing
   * is ever fetched for them.
   */
  private siblings(): { items: ViewerLocation[]; idx: number } | null {
    if (Client.getCurrentTargetId() !== this.location.targetId) return null;
    const items = mediaItems().map(el => ({
      path: el.dataset.path ?? '',
      mime: el.dataset.mime ?? '',
      targetId: this.location.targetId,
    }));
    const idx = items.findIndex(it => it.path === this.location.path);
    return idx < 0 ? null : { items, idx };
  }

  private goTo(location: ViewerLocation) {
    this.location = location;
    this.currentPath = location.path;
    this.show();
  }

  advance() {
    const sib = this.siblings();
    if (sib) this.goTo(sib.items[(sib.idx + 1) % sib.items.length]);
  }

  init() {
    // Suppress custom contextmenu handler inside the viewer so the browser's
    // native right-click menu works on images (save, copy image, etc.).
    // Attached to canvas so it persists across prev/next navigation.
    this.canvas.addEventListener('contextmenu', e => {
      e.stopImmediatePropagation();
    }, { capture: true });

    this.canvas.onclick = e => {
      if (this._winHandle) return;
      const target = e.target as HTMLElement;
      if (!this.canvas.contains(target) || this.canvas === target) {
        this.hide();
      }
    };
    this.button.onclick = _ => this.hide();

    document.addEventListener('keydown', e => {
      if (this.state === 'shown' && !this._winHandle) this._handleKey(e);
    });

    document.addEventListener('fullscreenchange', () => {
      if (document.fullscreenElement === this.viewer) {
        this.startFooterAutoHide();
      } else {
        this.stopFooterAutoHide();
      }
      this._updateScreenIcon();
    });

    (this.toolbar.querySelector(`.${NAMESPACE}-prev`)   as HTMLElement).onclick = () => this.prev();
    (this.toolbar.querySelector(`.${NAMESPACE}-next`)   as HTMLElement).onclick = () => this.next();
    (this.toolbar.querySelector(`.${NAMESPACE}-rotate`) as HTMLElement).onclick = () => this.rotate();
    (this.toolbar.querySelector(`.${NAMESPACE}-screen`) as HTMLElement).onclick = () => this.cycleScreen();
    (this.toolbar.querySelector(`.${NAMESPACE}-play`)   as HTMLElement).onclick = () => this.togglePlay();

    // Drag on the speed indicator to adjust play interval.
    // Drag right = slower, drag left = faster. 80ms per pixel.
    const speedEl = this.toolbar.querySelector<HTMLElement>(`.${NAMESPACE}-speed`)!;
    speedEl.addEventListener('mousedown', (e: MouseEvent) => {
      e.preventDefault();
      const startX = e.clientX;
      const startInterval = this.playInterval;

      const onMove = (me: MouseEvent) => {
        this.setPlayInterval(startInterval + (me.clientX - startX) * 80);
      };
      const onUp = () => {
        document.removeEventListener('mousemove', onMove);
        document.removeEventListener('mouseup', onUp);
        speedEl.classList.remove('dragging');
      };

      speedEl.classList.add('dragging');
      document.addEventListener('mousemove', onMove);
      document.addEventListener('mouseup', onUp);
    });

    this.state = 'hidden';
  }

  next() {
    const sib = this.siblings();
    if (sib && sib.idx < sib.items.length - 1) this.goTo(sib.items[sib.idx + 1]);
  }

  prev() {
    const sib = this.siblings();
    if (sib && sib.idx > 0) this.goTo(sib.items[sib.idx - 1]);
  }

  show() {
    if (this.state !== 'hidden' && this.state !== 'shown') return;
    this.state = 'showing';
    this.load();
    this._updateScreenIcon();
    if (!this._winHandle && _windowProvider && !this.viewer.isConnected) {
      this._openInWindow();
    }
    this._updateState?.(this.location);
    this.render();
  }

  render() {
    if (this.state !== 'showing') return;
    if (!this.viewer.isConnected) {
      if (this._winHandle) {
        this._winHandle.body.appendChild(this.viewer);
      } else {
        document.body.appendChild(this.viewer);
      }
    }
    if (this._winHandle) {
      // Keep the keys coming to this window when its content was replaced,
      // but don't take the focus from another window (this one may have
      // been opened by someone else).
      const root = this._winHandle.root;
      const active = document.activeElement;
      if (!active || active === document.body || root.contains(active)) root.focus({ preventScroll: true });
    } else {
      this.currentContent!.focus();
    }
    this.state = 'shown';
  }

  startFooterAutoHide() {
    this.viewer.addEventListener('mousemove', this.onViewerMouseMove);
    this.scheduleFooterHide();
  }

  stopFooterAutoHide() {
    this.viewer.removeEventListener('mousemove', this.onViewerMouseMove);
    clearTimeout(this.footerHideTimer);
    this.viewer.classList.remove('footer-hidden');
  }

  private scheduleFooterHide() {
    clearTimeout(this.footerHideTimer);
    this.footerHideTimer = window.setTimeout(() => {
      this.viewer.classList.add('footer-hidden');
    }, 2000);
  }

  private _handleKey(e: KeyboardEvent) {
    switch (e.key) {
      case 'ArrowLeft':   this.prev();               break;
      case 'ArrowRight':  this.next();               break;
      case 'Escape':      this.hide();               break;
      case 'r': case 'R': this.rotate();             break;
      case 'f': case 'F': this.toggleFullscreen();   break;
      case ' ': e.preventDefault(); this.togglePlay(); break;
      default: break;
    }
  }

  private _updateScreenIcon() {
    const icon = this.toolbar.querySelector<HTMLElement>(`.${NAMESPACE}-screen i`);
    if (!icon) return;
    if (document.fullscreenElement === this.viewer) {
      icon.className = 'bx bx-exit-fullscreen';
    } else if (this._winHandle) {
      icon.className = 'bx bx-fullscreen';
    } else {
      icon.className = _windowProvider ? 'bx bx-window-open' : 'bx bx-fullscreen';
    }
  }

  cycleScreen() {
    if (document.fullscreenElement === this.viewer) {
      document.exitFullscreen();
    } else if (this._winHandle) {
      this.toggleFullscreen();
    } else if (_windowProvider) {
      this._openInWindow();
    } else {
      this.toggleFullscreen();
    }
  }

  private _openInWindow() {
    if (!_windowProvider || this._winHandle) return;
    const title = this.title.textContent || tr('Viewer');
    const wh = _windowProvider(title, this._pendingWinOpts);
    this._pendingWinOpts = undefined;
    this._updateState = wh.updateState.bind(wh);
    wh.onRemoteState(loc => {
      if (loc.path !== this.location.path || loc.targetId !== this.location.targetId) this.navigateTo(loc);
    });
    wh.body.classList.add('viewer-window-body');
    this._winHandle = { body: wh.body, root: wh.root, close: wh.close.bind(wh) };
    this.viewer.classList.add('viewer-container--windowed');
    wh.show();
    wh.body.appendChild(this.viewer);
    wh.root.addEventListener('noodleos:keydown', this._handleWindowKey);
    this._updateScreenIcon();
    wh.addCloseListener(() => {
      if (!this._winHandle) return;
      this._winHandle.root.removeEventListener('noodleos:keydown', this._handleWindowKey);
      this._winHandle = undefined;
      this._updateState = undefined;
      this.viewer.classList.remove('viewer-container--windowed');
      this.pause();
      this.stopFooterAutoHide();
      this.rotation = 0;
      this.state = 'hidden';
      this._updateScreenIcon();
    });
  }

  hide() {
    if (document.fullscreenElement) document.exitFullscreen();
    this.pause();
    this.stopFooterAutoHide();
    this.rotation = 0;
    this.state = 'hiding';
    if (this._winHandle) {
      this._winHandle.root.removeEventListener('noodleos:keydown', this._handleWindowKey);
      this._winHandle.body.classList.remove('viewer-window-body');
      this._winHandle.close();
      this._winHandle = undefined;
      this.viewer.classList.remove('viewer-container--windowed');
    }
    this.viewer.remove();
    this.state = 'hidden';
  }

  setWinOpts(opts: NonNullable<typeof this._pendingWinOpts>): void {
    this._pendingWinOpts = opts;
  }

  navigateTo(location: ViewerLocation): void {
    if (this.state !== 'hidden' && this.state !== 'shown') return;
    this.goTo(location);
  }

  close() {
    if (this.state !== 'hidden' && this.state !== 'shown') return;
    this.state = 'closed';
  }

  destroy() {
    throw new Error('not implemented');
  }
}


function formatInterval(ms: number): string {
  const s = ms / 1000;
  return (Number.isInteger(s) ? s.toFixed(0) : s.toFixed(1)) + 's';
}


export default Viewer;
