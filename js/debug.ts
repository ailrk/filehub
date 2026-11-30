/*
 * Debug-only module.
 *
 * Workspace sync log: records every PUT send, GET receive, and
 * WorkspaceStateChanged SSE event so you can replay the sync history
 * in the debug modal.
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

function push(dir: SyncDir, label: string, detail: string): void {
  _log.push({ dir, label, detail, ts: Date.now() });
  if (_log.length > MAX_ENTRIES) _log.shift();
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
