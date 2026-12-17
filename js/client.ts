'use strict';

const SESSION_TARGET_KEY = 'noodleos-current-target';

function readCurrentTargetId(): string | null {
  const el = document.querySelector<HTMLElement>('.target-tab.current-target');
  if (!el) return null;
  const hxGet = el.getAttribute('hx-get');
  if (!hxGet) return null;
  try {
    const url = new URL(hxGet, window.location.origin);
    return url.searchParams.get('target');
  } catch {
    return null;
  }
}

function syncCurrentTarget(): void {
  const id = readCurrentTargetId();
  if (id) {
    sessionStorage.setItem(SESSION_TARGET_KEY, id);
    const url = new URL(window.location.href);
    if (url.searchParams.get('target') !== id) {
      url.searchParams.set('target', id);
      history.replaceState(null, '', url.toString());
    }
  }
}

export function getCurrentTargetId(): string | null {
  return sessionStorage.getItem(SESSION_TARGET_KEY);
}

// ---------------------------------------------------------------------------
// Session expiry
//
// The server answers 401 (not a redirect) to htmx / fetch / EventSource
// requests once the login is gone. The first 401 flips this flag and fires
// `noodleos:sessionExpired` on document.body exactly once; anything that talks
// to the server (sync, SSE) should stop when it sees it.
// ---------------------------------------------------------------------------

let _sessionExpired = false;

export function isSessionExpired(): boolean { return _sessionExpired; }

export function markSessionExpired(): void {
  if (_sessionExpired) return;
  _sessionExpired = true;
  document.body.dispatchEvent(new CustomEvent('noodleos:sessionExpired'));
}

export async function noodleosFetch(input: string, init?: RequestInit): Promise<Response> {
  const targetId = getCurrentTargetId();
  const headers = new Headers(init?.headers);
  if (targetId) headers.set('X-NoodleOS-TargetId', targetId);
  const res = await fetch(input, { ...init, headers });
  if (res.status === 401) markSessionExpired();
  return res;
}

export function init(): void {
  syncCurrentTarget();

  document.body.addEventListener('noodleos:targetChanged', syncCurrentTarget);

  document.body.addEventListener('htmx:configRequest', (e: any) => {
    const targetId = getCurrentTargetId();
    if (targetId) {
      e.detail.headers['X-NoodleOS-TargetId'] = targetId;
    }
  });

  // Don't fire more requests at a server that already said we're logged out.
  document.body.addEventListener('htmx:beforeRequest', (e: any) => {
    if (_sessionExpired) e.preventDefault();
  });

  document.body.addEventListener('htmx:responseError', (e: any) => {
    if (e.detail.xhr?.status === 401) markSessionExpired();
  });
}
