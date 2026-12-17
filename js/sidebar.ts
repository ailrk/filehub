/*
 * The sidebar's target tabs, across a re-render.
 *
 * Switching target re-renders the page (#index), sidebar included, and each
 * tab's second row is only filled afterwards: disk usage loads lazily (it
 * can be slow), and Home's summary is written by the client. So the rows
 * went blank for a moment on every switch.
 *
 * Here a row that comes back empty is given what it showed before the swap,
 * in the same frame. The fresh content replaces it when it arrives.
 */

interface Row { className: string; html: string }

const rowOf = (tab: Element) => tab.querySelector<HTMLElement>('.sidebar-usage');
const isFilled = (row: HTMLElement) =>
  !row.classList.contains('sidebar-usage-placeholder') && row.textContent!.trim() !== '';

/** What each tab's row shows, by the tab's link (which names its target). */
function filledRows(): Map<string, Row> {
  const rows = new Map<string, Row>();
  for (const tab of document.querySelectorAll('#side-bar .target-tab[hx-get]')) {
    const row = rowOf(tab);
    if (row && isFilled(row)) rows.set(tab.getAttribute('hx-get')!, { className: row.className, html: row.innerHTML });
  }
  return rows;
}

let before = new Map<string, Row>();

export function init(): void {
  document.body.addEventListener('htmx:beforeSwap', () => { before = filledRows(); });
  document.body.addEventListener('htmx:afterSwap', () => {
    for (const tab of document.querySelectorAll('#side-bar .target-tab[hx-get]')) {
      const row = rowOf(tab);
      const was = before.get(tab.getAttribute('hx-get')!);
      if (!row || !was || isFilled(row)) continue;
      // The element stays (it's the one that loads the fresh usage); only what it shows changes.
      row.className = was.className;
      row.innerHTML = was.html;
    }
  });
}
