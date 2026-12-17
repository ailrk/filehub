#!/usr/bin/env python3
"""A noodleOS auth plugin: passwords kept in a file of your own.

An auth plugin checks passwords for noodleOS: against LDAP, a company
directory, whatever you have. This one checks them against a file, and is the
protocol's example (the README's "Auth plugins"). It uses only Python's
standard library, and is what the tests run against.

    [[auth_plugin]]
    name    = "passwords"
    command = ["python3", "examples/auth-plugin/passwords.py", "/etc/noodleos/passwords"]

In noodleOS an admin then adds a user and picks "Password file" as how they
sign in. noodleOS keeps no password for that user: it asks this plugin.

The file has a line per person: their name, a colon, and their password
hashed (never the password itself). Make a line with

    python3 passwords.py --hash alice

A plugin talks to noodleOS over its stdin and stdout, in frames like LSP's:
headers, a blank line, a JSON-RPC 2.0 message. It answers two requests:

    initialize {"protocol": 1}
        -> {"protocol": 1, "kind": "auth", "label": "Password file"}
    verify {"username": "alice", "password": "..."}
        -> {"ok": true}   or   {"ok": false}

Only `{"ok": true}` lets someone in. An error (the file can't be read, the
directory is down) is shown to the person as "couldn't be checked".
"""

import getpass
import hashlib
import hmac
import json
import os
import sys

IN, OUT = sys.stdin.buffer, sys.stdout.buffer
ROUNDS = 600_000


# --- Passwords --------------------------------------------------------------

def hashed(password, salt, rounds=ROUNDS):
    return hashlib.pbkdf2_hmac("sha256", password.encode(), salt, rounds).hex()


def line_for(name, password):
    salt = os.urandom(16)
    return f"{name}:{ROUNDS}${salt.hex()}${hashed(password, salt)}"


def is_password_of(path, name, password):
    """Is this the password the file has for that name?"""
    found = False
    with open(path, encoding="utf-8") as f:
        for line in f:
            who, _, rest = line.strip().partition(":")
            if who != name or rest.count("$") != 2:
                continue
            rounds, salt, want = rest.split("$")
            # Compared in full whatever differs, so timing doesn't tell how much was right.
            found = hmac.compare_digest(hashed(password, bytes.fromhex(salt), int(rounds)), want) or found
    return found


# --- Frames: headers, a blank line, a body ----------------------------------

def read_message():
    """The next JSON-RPC message. Exits when noodleOS closes stdin."""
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
    return json.loads(IN.read(int(headers["content-length"])))


def reply(id, result=None, error=None):
    msg = {"jsonrpc": "2.0", "id": id}
    if error:
        msg["error"] = {"code": -32000, "message": error}
    else:
        msg["result"] = result
    body = json.dumps(msg).encode()
    OUT.write(f"Content-Length: {len(body)}\r\nContent-Type: application/json\r\n\r\n".encode() + body)
    OUT.flush()


# --- The plugin -------------------------------------------------------------

def main():
    if len(sys.argv) == 3 and sys.argv[1] == "--hash":
        print(line_for(sys.argv[2], getpass.getpass(f"Password for {sys.argv[2]}: ")))
        return
    if len(sys.argv) != 2:
        sys.exit("usage: passwords.py FILE   |   passwords.py --hash NAME")
    path = sys.argv[1]

    while True:
        msg = read_message()
        if "id" not in msg or "method" not in msg:
            continue  # a notification, or a response: nothing to do
        params = msg.get("params") or {}
        try:
            if msg["method"] == "initialize":
                reply(msg["id"], {"protocol": 1, "kind": "auth", "label": "Password file", "icon": "bx-file"})
            elif msg["method"] == "verify":
                reply(msg["id"], {"ok": is_password_of(path, params["username"], params["password"])})
            else:
                reply(msg["id"], error=f"unknown method {msg['method']}")
        except Exception as e:  # say so to noodleOS, and keep going
            reply(msg["id"], error=str(e))


if __name__ == "__main__":
    main()
