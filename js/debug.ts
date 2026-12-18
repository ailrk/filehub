/*
 * Debug-only module.
 *
 * Workspace sync log: records every PUT send, GET receive, and
 * WorkspaceStateChanged SSE event so you can replay the sync history
 * in Settings → Debug.
 */

const MAX_ENTRIES = 1000;

export type SyncDir = 'send' | 'recv' | 'event';

export interface SyncLogEntry {
  dir:    SyncDir;
  label:  string;
  detail: string;
  ts:     number;
}

const _log: SyncLogEntry[] = [];
const _listeners = new Set<(e: SyncLogEntry) => void>();

export function onSyncLog(cb: (e: SyncLogEntry) => void): () => void {
  _listeners.add(cb);
  return () => _listeners.delete(cb);
}

function push(dir: SyncDir, label: string, detail: string): void {
  const entry: SyncLogEntry = { dir, label, detail, ts: Date.now() };
  _log.push(entry);
  if (_log.length > MAX_ENTRIES) _log.shift();
  _listeners.forEach(cb => cb(entry));
}

export function logWorkspaceSend(detail: string): void {
  push('send', 'PUT /workspace/state', detail);
}

export function logWorkspaceRecv(detail: string): void {
  push('recv', 'GET /workspace/state', detail);
}

export function logWorkspaceEvent(detail: string): void {
  push('event', 'SSE WorkspaceStateChanged', detail);
}

export function getSyncLog(): readonly SyncLogEntry[] {
  return _log;
}
