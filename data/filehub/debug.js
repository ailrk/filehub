/*
 * Debug-only module.
 *
 * Workspace sync log: records every PUT send, GET receive, and
 * WorkspaceStateChanged SSE event so you can replay the sync history
 * in the debug modal.
 */
const MAX_ENTRIES = 1000;
const _log = [];
function push(dir, label, detail) {
    _log.push({ dir, label, detail, ts: Date.now() });
    if (_log.length > MAX_ENTRIES)
        _log.shift();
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
