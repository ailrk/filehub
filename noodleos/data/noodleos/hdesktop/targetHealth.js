/*
 * The mark beside a remote target in the sidebar: green while its files can
 * be got at, red when they can't. The server asks each remote target every
 * so often (a plugin's heartbeat, a request to an S3 bucket or a WebDAV
 * server) and this asks the server what it found. Targets on the server's
 * own disk have no mark: there's nothing to be out of reach.
 */
import { tr } from '../i18n.js';
import * as Client from '../client.js';
const EVERY_MS = 15_000;
let known = {};
/** Start asking, and keep the marks up as the sidebar is drawn again. */
export function init() {
    void ask();
    setInterval(() => void ask(), EVERY_MS);
    document.body.addEventListener('htmx:afterSettle', draw);
}
async function ask() {
    try {
        const res = await Client.noodleosFetch('/targets/health');
        if (!res.ok)
            return;
        known = await res.json();
        draw();
    }
    catch { /* offline: the marks stay as they were */ }
}
function draw() {
    for (const tab of document.querySelectorAll('.target-tab[data-target-id]')) {
        const up = known[tab.dataset.targetId];
        let mark = tab.querySelector('.target-health');
        if (up === undefined) {
            mark?.remove();
            continue;
        }
        if (!mark) {
            mark = document.createElement('span');
            mark.className = 'target-health';
            tab.querySelector('.target-tab-icon')?.append(mark);
        }
        mark.dataset.up = String(up);
        mark.title = up ? tr('Reachable') : tr("Can't be reached right now");
    }
}
