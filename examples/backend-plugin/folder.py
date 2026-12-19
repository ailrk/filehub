#!/usr/bin/env python3
"""A noodleOS backend plugin: a folder on disk, as target type "folder".

The simplest complete plugin, and the protocol's example (noodleOS's side is
noodleos-sidecar/NoodleOS/Sidecar/Protocol.hs, and the README's "Backend plugins"). It
answers one request at a time, uses only Python's standard library, and is
what the tests run against.

    [[backend_plugin]]
    type    = "folder"
    command = ["python3", "examples/backend-plugin/folder.py"]

    [[target]]
    type = "folder"
    root = "/srv/photos"
"""

import json
import mimetypes
import os
import shutil
import sys
import time
from datetime import datetime, timezone

IN, OUT = sys.stdin.buffer, sys.stdout.buffer
CHUNK = 64 * 1024
roots = {}  # target id -> its folder


# --- Frames: headers, a blank line, a body ----------------------------------

def read_frame():
    """('json', message) or ('data', stream, bytes). Exits when noodleOS closes stdin."""
    headers = {}
    while True:
        line = IN.readline()
        if not line:
            sys.exit(0)
        line = line.strip()
        if not line:
            break
        key, _, value = line.decode().partition(":")
        headers[key.strip().lower()] = value.strip()
    body = IN.read(int(headers["content-length"]))
    if headers.get("content-type", "").startswith("application/octet-stream"):
        return ("data", int(headers["stream"]), body)
    return ("json", json.loads(body))


def send_frame(body, content_type="application/json", stream=None):
    head = f"Content-Length: {len(body)}\r\nContent-Type: {content_type}\r\n"
    if stream is not None:
        head += f"Stream: {stream}\r\n"
    OUT.write(head.encode() + b"\r\n" + body)
    OUT.flush()


def reply(id, result=None, error=None):
    msg = {"jsonrpc": "2.0", "id": id}
    if error:
        msg["error"] = error
    else:
        msg["result"] = result
    send_frame(json.dumps(msg).encode())


class Fail(Exception):
    """An error noodleOS shows: kind is not_found, exists, invalid_path, denied, unsupported, internal."""
    def __init__(self, kind, message):
        super().__init__(message)
        self.kind = kind


# --- Files ------------------------------------------------------------------

def real(p):
    """The file on disk for a target path like "/a/b", refusing anything outside the root."""
    root = roots.get(p.get("target"))
    if root is None:
        raise Fail("invalid_path", "unknown target")
    path = os.path.normpath(os.path.join(root, p["path"].lstrip("/")))
    if path != root and not path.startswith(root + os.sep):
        raise Fail("invalid_path", "outside the folder")
    return root, path


def info(root, path):
    st = os.lstat(path)
    is_dir = os.path.isdir(path)
    rel = "/" + os.path.relpath(path, root) if path != root else "/"
    return {
        "path": rel.replace(os.sep, "/"),
        "type": "dir" if is_dir else "file",
        "size": None if is_dir else st.st_size,
        "mtime": datetime.fromtimestamp(st.st_mtime, timezone.utc).isoformat().replace("+00:00", "Z"),
        "mime": "inode/directory" if is_dir else (mimetypes.guess_type(path)[0] or "application/octet-stream"),
    }


def stat(p):
    root, path = real(p)
    if not os.path.lexists(path):
        raise Fail("not_found", "no such file")
    return info(root, path)


def list_(p):
    root, path = real(p)
    if not os.path.isdir(path):
        raise Fail("not_found", "no such folder")
    return [info(root, os.path.join(path, name)) for name in sorted(os.listdir(path))]


def read(p):
    """Send the bytes as frames of stream p["stream"], then an empty one."""
    _, path = real(p)
    with open(path, "rb") as f:
        f.seek(p.get("offset") or 0)
        left = p.get("length")
        while left is None or left > 0:
            data = f.read(CHUNK if left is None else min(CHUNK, left))
            if not data:
                break
            send_frame(data, "application/octet-stream", p["stream"])
            if left is not None:
                left -= len(data)
    send_frame(b"", "application/octet-stream", p["stream"])


def write(p):
    """The bytes follow the request as frames of stream p["stream"], ending with an empty one."""
    _, path = real(p)
    tmp = path + ".noodleos-part"
    with open(tmp, "wb") as f:
        while True:
            frame = read_frame()
            if frame[0] != "data" or frame[1] != p["stream"]:
                raise Fail("internal", "expected the file's data")
            if not frame[2]:
                break
            f.write(frame[2])
    os.replace(tmp, path)


def move(p):
    for src, dst in p["moves"]:
        _, a = real({**p, "path": src})
        _, b = real({**p, "path": dst})
        if os.path.lexists(b):
            raise Fail("exists", f"{dst} already exists")
        shutil.move(a, b)


def rename(p):
    _, path = real(p)
    if "/" in p["name"] or p["name"] in ("", ".", ".."):
        raise Fail("invalid_path", "not a name")
    new = os.path.join(os.path.dirname(path), p["name"])
    if os.path.lexists(new):
        raise Fail("exists", "that name is taken")
    os.rename(path, new)


def delete(p):
    root, path = real(p)
    if path == root:
        raise Fail("denied", "won't delete the whole folder")
    if os.path.isdir(path) and not os.path.islink(path):
        shutil.rmtree(path)
    else:
        os.remove(path)


def new_file(p):
    root, path = real(p)
    with open(path, "xb"):
        pass
    return info(root, path)


def new_folder(p):
    root, path = real(p)
    os.mkdir(path)
    return info(root, path)


def usage(p):
    total, used, _ = shutil.disk_usage(roots[p["target"]])
    return {"used": used, "total": total}


def changes_since(p):
    """The folders that changed since the cursor we gave last time (ours is a time).

    A plugin for a service asks the service's own feed of changes; a folder on a
    disk has none, so this looks at every folder's time of last change, and at
    the files': a folder's own time doesn't move when a file in it is written.
    """
    root = roots[p["target"]]
    now = str(time.time_ns())
    if p.get("cursor") is None:
        return {"cursor": now, "changes": []}
    since = int(p["cursor"])
    changed = set()
    for folder, _, files in os.walk(root):
        rel = "/" + os.path.relpath(folder, root).replace(os.sep, "/") if folder != root else "/"
        times = [os.lstat(folder).st_mtime_ns] + [os.lstat(os.path.join(folder, f)).st_mtime_ns for f in files]
        if max(times) >= since:
            changed.add(rel)
    return {"cursor": now, "changes": [{"path": path} for path in sorted(changed)]}


def open_target(p):
    root = os.path.realpath(p["config"].get("root", ""))
    if not os.path.isdir(root):
        raise Fail("invalid_path", f"no such folder: {root}")
    roots[p["target"]] = root
    return {"name": os.path.basename(root) or root, "location": root}


def close_target(p):
    roots.pop(p["target"], None)


def initialize(p):
    return {
        "protocol": 1,
        "label": "Folder (example plugin)",
        "icon": "bx-folder",
        "fields": [{"key": "root", "label": "Folder", "placeholder": "/path/to/folder", "required": True}],
        "supports": {"folders": True, "symlinks": False, "usage": True, "zip": False, "changes": True},
    }


METHODS = {
    "initialize": initialize, "target/open": open_target, "target/close": close_target,
    "stat": stat, "list": list_, "read": read, "write": write, "move": move, "rename": rename,
    "delete": delete, "newFile": new_file, "newFolder": new_folder, "usage": usage,
    "changes/since": changes_since,
    "ping": lambda params: None,   # noodleOS asking, now and then, whether we're still here
}

ERRORS = {FileNotFoundError: "not_found", FileExistsError: "exists", PermissionError: "denied",
          NotADirectoryError: "invalid_path", IsADirectoryError: "invalid_path"}


def main():
    while True:
        frame = read_frame()
        if frame[0] != "json" or "method" not in frame[1]:
            continue  # stray data, or a response: nothing to do
        msg = frame[1]
        method = METHODS.get(msg["method"])
        try:
            if method is None:
                raise Fail("unsupported", f"unknown method {msg['method']}")
            result = method(msg.get("params") or {})
            if "id" in msg:
                reply(msg["id"], result)
        except Exception as e:  # report it to noodleOS, and keep going
            kind = e.kind if isinstance(e, Fail) else ERRORS.get(type(e), "internal")
            if "id" in msg:
                reply(msg["id"], error={"code": -32000, "message": str(e), "data": {"kind": kind}})


if __name__ == "__main__":
    main()
