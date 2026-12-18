/*
 * Debug-only module.
 *
 * Workspace sync log: records every PUT send, GET receive, and
 * WorkspaceStateChanged SSE event so you can replay the sync history
 * in Settings → Debug.
 */
const MAX_ENTRIES = 1000;
const _log = [];
const _listeners = new Set();
export function onSyncLog(cb) {
    _listeners.add(cb);
    return () => _listeners.delete(cb);
}
function push(dir, label, detail) {
    const entry = { dir, label, detail, ts: Date.now() };
    _log.push(entry);
    if (_log.length > MAX_ENTRIES)
        _log.shift();
    _listeners.forEach(cb => cb(entry));
}
export function logWorkspaceSend(detail) {
    push('send', 'PUT /workspace/state', detail);
}
export function logWorkspaceRecv(detail) {
    push('recv', 'GET /workspace/state', detail);
}
export function logWorkspaceEvent(detail) {
    push('event', 'SSE WorkspaceStateChanged', detail);
}
export function getSyncLog() {
    return _log;
}
