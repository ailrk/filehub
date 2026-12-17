/*
 * Light or dark. It's this browser's choice: kept in localStorage, and put
 * on the page's root as data-theme, which picks the colours in /theme.css.
 * The server is never asked. A browser that hasn't chosen follows the
 * server's default (Settings), which the page sets before it first paints
 * (themeBoot in Template/Common.hs).
 *
 * Any element with data-action="toggle-theme" switches it.
 */

export type Theme = 'light' | 'dark';

const KEY = 'noodleos-theme';
const root = document.documentElement;

export function current(): Theme {
  return root.dataset.theme === 'light' ? 'light' : 'dark';
}

export function toggle(): void {
  const next: Theme = current() === 'light' ? 'dark' : 'light';
  try { localStorage.setItem(KEY, next); } catch { /* private mode: until the page is left */ }
  show(next);
}

function chosen(): Theme | null {
  try {
    const stored = localStorage.getItem(KEY);
    return stored === 'light' || stored === 'dark' ? stored : null;
  } catch { return null; }
}

function show(theme: Theme): void {
  if (theme === current()) return;
  root.dataset.theme = theme;
  document.dispatchEvent(new CustomEvent('noodleos:themeChanged'));
}

document.addEventListener('click', e => {
  if ((e.target as Element).closest('[data-action="toggle-theme"]')) toggle();
});

// Another tab of this browser switched.
window.addEventListener('storage', e => {
  if (e.key === KEY) show(chosen() ?? current());
});

// Settings changed the default (its section says the new one): follow it, unless this browser chose.
document.addEventListener('htmx:afterSwap', () => {
  const fallback = document.querySelector<HTMLElement>('[data-default-theme]')?.dataset.defaultTheme;
  if (!chosen() && (fallback === 'light' || fallback === 'dark')) show(fallback);
});
