'use strict';

const SESSION_TARGET_KEY = 'filehub-current-target';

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

export function filehubFetch(input: string, init?: RequestInit): Promise<Response> {
  const targetId = getCurrentTargetId();
  const headers = new Headers(init?.headers);
  if (targetId) headers.set('X-Filehub-TargetId', targetId);
  return fetch(input, { ...init, headers });
}

export function init(): void {
  syncCurrentTarget();

  document.body.addEventListener('filehub:targetChanged', syncCurrentTarget);

  document.body.addEventListener('htmx:configRequest', (e: any) => {
    const targetId = getCurrentTargetId();
    if (targetId) {
      e.detail.headers['X-Filehub-TargetId'] = targetId;
    }
  });
}
