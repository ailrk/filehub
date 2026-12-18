/*
 * Light or dark. It's this browser's choice: kept in localStorage, and put
 * on the page's root as data-theme, which picks the colours in /theme.css.
 * The server is never asked. A browser that hasn't chosen has the config's
 * theme, which the page sets before it first paints (themeBoot in
 * Server/Static.hs).
 *
 * An element with data-action="toggle-theme" switches it; one with
 * data-set-theme="light" (or "dark") picks that one.
 */

export type Theme = 'light' | 'dark';

const KEY = 'noodleos-theme';
const root = document.documentElement;

export function current(): Theme {
  return root.dataset.theme === 'light' ? 'light' : 'dark';
}

export function toggle(): void {
  choose(current() === 'light' ? 'dark' : 'light');
}

function choose(theme: Theme): void {
  try { localStorage.setItem(KEY, theme); } catch { /* private mode: until the page is left */ }
  show(theme);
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
  const el = e.target as Element;
  const picked = el.closest<HTMLElement>('[data-set-theme]')?.dataset.setTheme;
  if (picked === 'light' || picked === 'dark') choose(picked);
  else if (el.closest('[data-action="toggle-theme"]')) toggle();
});

// Another tab of this browser switched.
window.addEventListener('storage', e => {
  if (e.key === KEY) show(chosen() ?? current());
});
