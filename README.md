<p align="center">
  <img src="./doc/noodleos-chan.png" alt="noodleos chan" width="200" />
</p>

# noodleOS

noodleOS is a self-hosted file browser that runs in your web browser. Point it at local
folders, S3 buckets and WebDAV servers, and it shows them side by side in one interface. You can browse,
preview, upload, move and share files, and copy files from one place to another, for
example from a local folder into a bucket.

It's a single binary with no database. Configure it with command line flags or a TOML file.

## What it does

- **Local folders, S3 buckets, WebDAV servers and Google Drive in one place.** Each one
  shows up as a tab in the sidebar. S3 buckets are browsed by folder, like a normal disk.
- **Backend plugins** for any other storage: a program in any language that noodleOS
  starts and talks to over stdin and stdout.
- **Logins your way:** users with passwords, single sign-on (OpenID Connect), or an
  **auth plugin** that checks passwords against the directory you already have.
- **The usual file operations:** upload (button or drag and drop), new file or folder,
  rename, delete, copy, cut and paste, drag files into folders. Copy and paste works
  between folders and buckets too.
- **Previews** for images, video, audio and PDF, with a slideshow for photos. Text files
  open in an editor.
- **Thumbnail and list views**, sorting by name, date or size, and search as you type.
- **Share links** for a file: permanent, single use, or expiring after some hours, with
  an optional passcode.
- **A desktop.** Files and the viewer open in windows that you can move, resize and
  minimize. Pin files to the Home desktop. Your windows and layout follow you across
  tabs and devices.
- **Plugins**, from a one-line "open in another site" menu entry up to small apps
  written in JavaScript.
- **Login** with usernames and passwords, or with an OpenID Connect provider.
- **A phone layout**, light and dark themes, and 12 languages.
- **Read-only mode**, for when you only want people to look.

## Install

**Binary.** Download a build for your platform from the
[releases page](https://github.com/ailrk/filehub/releases) and put `noodleos` somewhere
on your `PATH`.

**Nix.** The flake provides the package (`packages.default`) and a NixOS module
(`nixosModules.default`). See [Nix](#nix) below.

**Docker.** `docker build -t noodleos .` makes an image with the server and the storage
plugins. See [Docker](#docker) below.

## Quick start

```sh
noodleos --port 8080 --fs ~/Documents --fs ~/Pictures
```

Then open <http://localhost:8080>. Each `--fs` adds a folder; `--port` is the only
required option. Buckets, WebDAV servers and drives are added in a config file (below),
each through its backend plugin.

Other useful flags:

| Flag | What it does |
| --- | --- |
| `--theme dark\|light` | Default theme (dark if not set) |
| `--locale <code>` | Default language: `en`, `zh_cn`, `zh_tw`, `zh_hk`, `ja`, `es`, `fr`, `de`, `ko`, `ru`, `pt`, `it` |
| `--readonly` | Hide everything that changes files |
| `--recover` | Let the setup secret make one more admin (a forgotten password) |
| `--plugin-js <file>` | Load a JavaScript plugin (repeatable) |
| `--config <file>` | Read a TOML config file (repeatable) |
| `--trust-proxy` | noodleOS is behind a reverse proxy: take clients' addresses from `X-Forwarded-For` (or `trust_proxy = true`). Without it the header is ignored, so rate limits can't be dodged with it |
| `--state <file>` | The state file (SQLite): Settings changes, sessions, share links, history. Or `state = "<file>"` in the config file; default `~/.local/state/noodleos/noodleos.db`; `:memory:` keeps nothing |
| `-v`, `-vv`, `-vvv` | More logging |

## Config file

Anything beyond a quick test is easier to keep in a file:

```toml
port      = 8080
theme     = "light"        # or "dark"
locale    = "en"
readonly  = false
verbosity = "info"         # "attention", "info" or "trace"

# Load JavaScript plugins
plugin_js = ["/etc/noodleos/plugins/word-count.js"]

[[target]]
type = "fs"
root = "$HOME/Documents"   # environment variables are expanded

# Storage that isn't a folder on this machine comes from a backend plugin: a
# program noodleOS starts. `env` names the environment variables it's given.
[[backend_plugin]]
type    = "s3"
command = ["noodleos-s3"]
env     = ["AWS_ACCESS_KEY_ID", "AWS_SECRET_ACCESS_KEY", "AWS_ENDPOINT_URL", "AWS_REGION", "AWS_DEFAULT_REGION"]

[[backend_plugin]]
type    = "webdav"
command = ["noodleos-webdav"]
env     = ["NOODLEOS_DAV_PASS"]

[[target]]
type   = "s3"
bucket = "photos"

[[target]]
type         = "webdav"
url          = "https://cloud.example.com/remote.php/dav/files/alice"
username     = "alice"
password_env = "NOODLEOS_DAV_PASS"   # the environment variable holding the password

# Ask for logins: whoever has this makes the first admin, in the browser (see Login)
setup_secret = "a long random string"
```

```sh
noodleos --config noodleos.toml
```

You can pass `--config` more than once. Later files override single values and add to
lists (targets, logins, plugins). Command line flags override the files.

### S3

Buckets are served by the `noodleos-s3` plugin (`nix build .#noodleos-s3`; declare it as
above). It finds AWS credentials the standard way (`AWS_ACCESS_KEY_ID`,
`AWS_SECRET_ACCESS_KEY`, `AWS_SESSION_TOKEN`, or your AWS config files): name the
variables it needs in the plugin's `env`. For other S3-compatible services such as
Cloudflare R2, MinIO or SeaweedFS, also set `AWS_ENDPOINT_URL`
(`https://<account>.r2.cloudflarestorage.com`).

S3 has no real folders. A `/` in an object's key is taken as a folder separator, so a
bucket looks and behaves like a disk: open folders, move files between them, download a
folder as a zip, and so on. The one thing you can't make is an empty folder. Listing a
folder only asks S3 for that folder's contents, so large buckets stay fast.

Others write to a bucket too. noodleOS walks a bucket every six hours to keep up, and
sees a folder afresh whenever someone opens it. To be told as it happens instead, have the
bucket send its event notifications (objects created and removed) to an SQS queue, and
give the queue's URL as `events_queue`:

```toml
[[target]]
type         = "s3"
bucket       = "photos"
events_queue = "https://sqs.eu-west-1.amazonaws.com/123456789012/photos-events"
```

The queue is read with the same AWS credentials (they need `sqs:ReceiveMessage` and
`sqs:DeleteMessage` on it), in the region its URL names. Events sent through an SNS topic
work too. If the queue can't be read, the plugin says so in its log (Settings → Debug) and
keeps trying; the six-hourly walk goes on meanwhile.

Who runs the bucket decides where its events can go, so there's a setting for each:

| The bucket is on | Its events go to | Settings on the target |
|---|---|---|
| AWS | an SQS queue | `events_queue`: the queue's URL |
| Cloudflare R2 | a Cloudflare Queue with an HTTP pull consumer | `cloudflare_queue = "<account id>/<queue id>"`, and `cloudflare_token_env`: the variable with an API token that may pull from the queue and acknowledge (default `CLOUDFLARE_API_TOKEN`) |
| MinIO, Ceph (anything that sends S3's events to an address) | noodleOS's webhook for the target | `webhook_token_env`: the variable with the token the events come with |

A variable named there must be among the plugin's `env`. The webhook of a target is
`POST /targets/<the target's id>/webhook` on noodleOS, which the store must be able to
reach; it takes S3's event JSON, with the token as `Authorization: Bearer <token>` (MinIO:
the webhook target's `auth_token`). A target's id is in its address in the browser.

### WebDAV

A WebDAV target is a folder on a WebDAV server, served by the `noodleos-webdav` plugin
(`nix build .#noodleos-webdav`; declare it as above): Nextcloud and ownCloud, most NAS
boxes, Fastmail, and anything [rclone](https://rclone.org) can reach, through
`rclone serve webdav` (Dropbox, OneDrive, B2, …):

```sh
rclone serve webdav remote: --addr 127.0.0.1:8090 --user me --pass "$PASS"
NOODLEOS_DAV_PASS="$PASS" noodleos --config noodleos.toml   # with a [[target]] like the one above
```

The password never goes in the config file: `password_env` names the environment
variable that holds it (`NOODLEOS_WEBDAV_PASSWORD` if you don't name one), and that
variable must be among the plugin's `env`. The username can also go in the URL
(`https://alice@cloud.example.com/…`).

Settings → Storage asks for the URL, the username and the name of the password
variable. A target is checked when you add it, so a wrong login or URL is reported right
away. Usage shows in the sidebar if the server reports a quota.

On Nextcloud and ownCloud, what others change on the server shows up within a minute or
so: a folder there says when anything under it changed, so looking costs one request
when nothing did. Other WebDAV servers can't say, and are walked every six hours.

### Backend plugins

Only folders on this machine are built in. Every other kind of storage is a **backend plugin** (a *sidecar*, in the
code: `NoodleOS.Sidecar.*`) adds a target type: a program noodleOS starts and talks to over
its stdin and stdout. It can be written in any
language. [`examples/backend-plugin/folder.py`](examples/backend-plugin/folder.py) is a
complete one in about 250 lines of standard-library Python.

```toml
[[backend_plugin]]
type    = "folder"                                    # the [[target]] type it provides
command = ["python3", "examples/backend-plugin/folder.py"]
env     = ["FOLDER_TOKEN"]                            # the only variables it sees (plus PATH and HOME)

[[target]]
type = "folder"            # every key but `type` is passed to the plugin as is
root = "/srv/photos"
```

Plugins are started by noodleOS, so it controls their lifetime and resources. They're only
listed in config files: Settings can add targets of a plugin's type, never a plugin. A
plugin that crashes is started again, and its targets reopened.

**Protocol.** Messages are frames: headers, a blank line, a body, as in LSP.

```
Content-Length: 77
Content-Type: application/json

{"jsonrpc":"2.0","id":7,"method":"list","params":{"target":"t1","path":"/a"}}
```

JSON bodies are [JSON-RPC 2.0](https://www.jsonrpc.org/specification). File contents
travel in binary frames (`Content-Type: application/octet-stream`, with a `Stream: n`
header), ending with an empty one. noodleOS may send several requests without waiting; a
plugin may answer in any order, or one at a time.

1. `initialize {protocol: 1}`: the plugin answers with its `label`, an `icon` (a
   [Boxicons](https://boxicons.com) class), the `fields` Settings asks for
   (`{key, label, placeholder, required}`), and what it `supports`:
   `{folders, symlinks, usage, zip, concurrent}`. With `concurrent`, a plugin takes the
   frames of several requests mixed (an upload's data between other requests), so one
   upload doesn't hold up the rest; without it, a `write`'s data follows it unbroken.
2. `target/open {target, config}`: check a target's settings; answer `{name, location}`.
3. Storage requests. Paths are always inside the target, `/a/b` from its root:

| Method      | Params                        | Answer                          |
|-------------|-------------------------------|---------------------------------|
| `stat`      | `path`                        | a file                          |
| `list`      | `path`                        | the files in a folder           |
| `read`      | `path`, `offset?`, `length?`, `stream` | data frames of `stream`, an empty one, then the answer |
| `write`     | `path`, `stream`, `size`?     | noodleOS sends the data frames right after the request, then an empty one (`size`: how many bytes, when it knows) |
| `move`      | `moves: [[from, to]]`         |                                 |
| `rename`    | `path`, `name`                |                                 |
| `delete`    | `path`                        |                                 |
| `newFile`   | `path`                        | the file                        |
| `newFolder` | `path`                        | the folder (if `folders`)       |
| `copyLink`  | `from`, `to`                  | (if `symlinks`)                 |
| `zip`       | `path`, `stream`              | a folder as a zip (if `zip`; otherwise noodleOS zips it) |
| `usage`     |                               | `{used, total?}` (if `usage`)   |
| `changes/since` | `cursor`                  | `{cursor, changes: [{path, below?}]}` (if `changes`) |

Every request but `initialize` and `ping` has `target`. A file is
`{path, type: "file"|"dir", size?, mtime?, atime?, mime?, link?: "none"|"link"|"broken"}`.
Errors are JSON-RPC errors whose `data.kind` is `not_found`, `exists`, `invalid_path`,
`denied`, `unsupported`, `sign_in` or `internal`; their message is shown to the user. What a plugin
may send unasked are notifications: `log`, `changed` and `window` (below). A plugin exits when its stdin
closes.

A plugin whose files are behind a sign-in says `"signIn": true` in `supports`, and
answers `target/open` with a `sign_in` error while nobody is signed in. The target is then
kept, signed out; when an admin clicks it, noodleOS asks `auth/begin {target, config,
redirect}` for `{url}`, the address to send the browser to, where `redirect` is where the
service must send it back. What comes back (`code`, `state`, `error`) is given to
`auth/finish {target, config, query}`, which answers `{credential}`: anything the plugin
needs to open the target later. noodleOS keeps it in the state file and sends it as
`credential` with every `target/open`; the plugin keeps nothing itself.

Others write to the same storage, so noodleOS keeps up with it: what it knows of a folder
(what a search finds, what a page shows) is put right when the folder changes. A plugin
that says `"changes": true` in `supports` is asked `changes/since {target, cursor}` every
minute: it answers the folders that aren't what they were since `cursor` (`below: true`:
nor is anything under it), and the cursor for next time. Asked with no cursor, it answers
the cursor for now and no changes. A plugin that can't go on from a cursor (too old) says
everything changed: `{path: "/", below: true}`. noodleOS keeps the cursor across restarts.
What a service sends to an address when something happens can come through noodleOS: a
plugin that says `"webhook": true` in `supports` is handed, as `webhook {target,
authorization, body}`, the JSON posted to `/targets/<id>/webhook` and the `Authorization`
header it came with. It's the plugin that knows whether that's really from its service:
an error refuses it (noodleOS answers 403). That address isn't behind a login.

A plugin that knows the moment something changes (it's told by its service) needn't wait
to be asked: it sends the notification `changed {target}`, and noodleOS asks
`changes/since` at once. A plugin that doesn't say `changes` is walked whole every six
hours instead; so is a target `changes/since` answers `unsupported` for.

Bytes are counted by the stream, if the plugin says `"window": true` in `supports` (the
handshake's `initialize` has `window: true` when noodleOS counts too). Then each side may
have 4 MiB of a stream on their way that the other hasn't taken, and waits to send more
until told so: the taker sends the notification `window {stream, bytes}` as it takes them,
a megabyte or so at a time. A slow download or upload then holds up only itself, never the
frames of other requests behind it. A plugin that doesn't count is sent, and may send,
bytes as fast as the pipe takes them.

Every 10 seconds noodleOS sends `ping`, with no params, to see that the plugin still
answers; a running program can be stuck. Any answer counts, an error for an unknown method
too, but answer it at once, not behind other work. Settings → Debug → Plugins shows whether
each plugin is running and how long ago it answered.

noodleOS checks every answer: a path outside the folder asked about, a name that isn't
valid, oversized frames and requests that take too long are refused, so a plugin can't
reach past its own targets.

The plugins noodleOS ships are in [`plugins/`](plugins): Google Drive and SFTP, below.
In Haskell, the [`noodleos-sidecar`](noodleos-sidecar) library has the protocol and a
runtime (`NoodleOS.Sidecar.Plugin`): give it the handshake answer and a handler, and it
does the framing, concurrency and streaming.

### Google Drive

Google Drive is a backend plugin, [`noodleos-gdrive`](plugins/gdrive): a separate program,
so noodleOS doesn't link Google's code and doesn't need it to build. Build it with
`nix build .#noodleos-gdrive` (or `cabal build exe:noodleos-gdrive`).

```toml
[[backend_plugin]]
type    = "gdrive"
command = ["/path/to/noodleos-gdrive"]

[[target]]
type        = "gdrive"
credentials = "/var/lib/noodleos/gdrive.json"
# folder       = "https://drive.google.com/drive/folders/…"   # a folder, not all of My Drive
# shared_drive = "0AB…"                                       # a shared drive (its link or id)
# trash        = false                                        # delete for good, not to the trash
```

Who the target is in Drive comes from signing in, or from a credentials file:

- **Your own Drive, signed in from noodleOS:** in the
  [Cloud console](https://console.cloud.google.com), enable the Drive API, make an OAuth
  client of type *Desktop app* and download its JSON. Name it as the target's `client`
  (`client = "/var/lib/noodleos/client.json"`) with no `credentials`. The target shows
  signed out; an admin clicks it, signs in to Google, and comes back to it connected.
  noodleOS keeps what the sign-in gave in its state file. Google only sends the browser
  back to an `http://localhost` or `http://127.0.0.1` address, or one registered with the
  client, so sign in from a browser that reaches noodleOS that way (an ssh tunnel does).
- **Your own Drive, signed in from a terminal:** `noodleos-gdrive login client.json
  gdrive.json` prints a link to sign in with (on a server, forward the port it names over
  ssh), and saves your refresh token to `gdrive.json`, to name as `credentials`.
- **A service account:** its JSON key. It sees what's shared with it; in a Workspace
  domain with domain-wide delegation, `subject = "user@example.com"` acts as that user.

How Drive appears as files:

- Google Docs, Sheets, Slides and Drawings appear as `.docx`, `.xlsx`, `.pptx` and `.png`,
  exported when read. They can be renamed, moved and deleted, but not overwritten. Forms
  and Sites have no file to give, so they aren't shown.
- Shortcuts are links, to files or folders.
- Drive allows two files of one name in a folder; the oldest keeps the name and the
  others get part of their id: `photo.jpg`, `photo (~1a2B3c4D).jpg`. A `/` in a name
  shows as `∕`.
- Uploads stream in 8 MiB chunks and resume if a chunk fails. Requests Google turns away
  for being busy are retried, and deletes go to Drive's trash unless `trash = false`.
- Folder listings are kept for 20 seconds, so a change made elsewhere in Drive can take
  that long to show.

On NixOS:

```nix
services.noodleos.main = {
  enable = true;
  gdrive.enable = true;
  gdrive.targets = [ { credentials = "/var/lib/noodleos/gdrive.json"; } ];
};
```

### SFTP

SFTP is a backend plugin, [`noodleos-sftp`](plugins/sftp): a folder on a machine reached
over SSH. Build it with `nix build .#noodleos-sftp` (or `cabal build exe:noodleos-sftp`).

```toml
[[backend_plugin]]
type    = "sftp"
command = ["/path/to/noodleos-sftp"]
env     = ["SSH_AUTH_SOCK"]          # if keys come from an agent

[[target]]
type     = "sftp"
host     = "files.example.com"       # or a Host from ~/.ssh/config
user     = "ann"                     # optional
port     = "2222"                    # optional
folder   = "/srv/files"              # optional: the home folder otherwise
identity = "/etc/noodleos/id_ed25519"  # optional: a private key file
```

The plugin runs `ssh` (it must be on the PATH) for each target, as whoever runs noodleOS,
with their keys, known hosts and `~/.ssh/config`. Sign-in is by key only: `ssh` is never
asked for a password, and it refuses a host whose key it doesn't know yet, so connect
once by hand first (`ssh ann@files.example.com`) to accept it. The connection is made
when first needed and again if it drops. Links show as what they point to; uploads are
written beside the file and put in place when whole, where the server can do that.

### Login

Out of the box, anyone who can reach the server can use it. To have people log in, give
noodleOS a **setup secret**: `setup_secret = "…"` in the config file, or the
`NOODLEOS_SETUP_SECRET` environment variable (not a flag: those show in process lists).

The first time you open noodleOS after that, the login page is a setup page. Enter the
secret, a name and a password, and you're the admin. From then on the secret does
nothing, and everyone else is added by an admin, in the Users tool (see below). No one's
password is in the config file.

- **The last admin can't be removed** or made an ordinary user: make someone else an admin first.
- **Forgot the password?** Stop noodleOS and start it once with `--recover`: the setup page
  is back, and the secret makes one more admin. Only someone who can run noodleOS and knows
  the secret can do this.

People can also sign in through an OpenID Connect provider:

```toml
[[oidc]]
name          = "Authelia"
issuer        = "https://auth.example.com"
client_id     = "noodleos"
client_secret = "..."
grant_type    = "authorization_code"
redirect_uri  = "https://files.example.com/login/auth/oidc/callback"
allowed_users = ["alice", "bob"]
# require_verified_email = false     # only for a provider that checks emails but doesn't say so
```

Who someone is, to noodleOS, is the **email** their provider reports, so it has to be one
the provider checked: a sign-in is taken only if it says `email_verified: true`. Some
providers never send that claim. If yours verifies its users' emails anyway, set
`require_verified_email = false` for it; an explicit "not verified" is refused either way.

Logging in also turns on desktop sync between devices (see [The desktop](#the-desktop)).

### Auth plugins

If your people's passwords already live somewhere (LDAP, a company directory, a file), an
**auth plugin** lets noodleOS ask there instead of keeping passwords of its own. Like a
backend plugin, it's a program in any language that noodleOS starts and talks to over its
stdin and stdout. [`examples/auth-plugin/passwords.py`](examples/auth-plugin/passwords.py)
is a complete one in about 120 lines of standard-library Python.

```toml
[[auth_plugin]]
name    = "passwords"                 # what the users made through it are bound to
command = ["python3", "examples/auth-plugin/passwords.py", "/etc/noodleos/passwords"]
env     = []                          # the only variables it sees (plus PATH and HOME)
```

In the Users tool, an admin adds someone and picks the plugin as how they sign in. That
person logs in on the ordinary login page, with their name and password; noodleOS asks
the plugin whether the password is theirs, and keeps none for them.

- **The plugin only checks passwords.** Who exists, who is an admin and what each may do
  is still said in noodleOS: someone the plugin knows but no admin added doesn't get in.
- **Each user has one way in.** A user made through a plugin is checked by that plugin
  only; everyone else is checked by noodleOS as before.
- **If the plugin is down**, its users are told their password couldn't be checked, and
  noodleOS starts the plugin again. Keep an admin with a password of noodleOS's own, so
  you're never locked out.

The protocol is the backend plugins' (frames of JSON-RPC 2.0, see
[Backend plugins](#backend-plugins)), with two requests:

| Request | Params | Result |
|---|---|---|
| `initialize` | `{"protocol": 1}` | `{"protocol": 1, "kind": "auth", "label": "Company directory", "icon": "bx-id-card"}` (`icon` is optional) |
| `verify` | `{"username": "alice", "password": "…"}` | `{"ok": true}` or `{"ok": false}` |

Only `{"ok": true}` lets someone in. An error, or any other answer, counts as "couldn't be
checked", never as a yes. Auth plugins are set in the config file only.

### Users and permissions

**Admins** may do everything, and they manage everyone else. The first is made with the
setup secret (see Login), and is **root**: any admin can make someone an admin, but only
root changes or removes another admin, and root always stays one. Everyone has a **Users** tool on the Home desktop: it lists who's
here (with a search) and the rooms (see [The desktop](#the-desktop)). For an admin it's also
where users are added, made admins, and given what each may do. Users and their grants are
kept in the state file.

A user can do nothing until granted something, or added to a room that grants it (see
[The desktop](#the-desktop)). A grant names a target, a folder in it, and
rights that hold there and below:

| Right | Allows |
| --- | --- |
| `list` | Seeing what's in a folder |
| `read` | Opening and downloading files |
| `write` | Uploading, creating, renaming, moving in: adding files, never replacing one |
| `delete` | Deleting, moving out, and (with `write`) saving over or replacing a file |
| `share` | Making share links (and managing those of files they may share) |

A user sees only the targets they hold a grant in, and inside one only the way down to what
they were granted. Every request is checked where it reaches storage, whatever the backend,
plugins' included. A symlink in a granted folder doesn't lead out of the grant: what it
points to must be granted too. Settings (targets, plugins, defaults) is for admins.

- **Share links** can do no more than whoever made them. A link reads its file or folder
  and nothing else, and stops working when its maker may no longer share that file (the
  right was taken away, or they were removed).
- **History** shows a user their own operations. Admins see everyone's, and whose each was.
- **Sessions:** the Users tool shows where each user is signed in, and can log them out
  everywhere. Removing a user, or changing their password, does that too.

A user signs in with a password the admin sets (or one an [auth plugin](#auth-plugins) checks), or through OIDC: then the admin adds them by
**email**, and only emails added get in. With several providers, the admin says which one
a user signs in through, so the same email at another provider isn't them. (To be the
first admin through OIDC, give your email instead of a password on the setup page.) A
user's name can't be changed once made: it's what they log in with, and no two people
have the same one.

Without a setup secret, users or `[[oidc]]`, noodleOS asks no one who they are, and everyone
may do everything.

### Changing settings from the UI

The gear icon in the bottom right opens the Settings window. There an admin can add and
remove targets and plugins, and set the language of new sign-ins, without restarting. The
changes are kept in the state file (`--state`), with sessions, share links and history, so
they're there after a restart. Your config files are never edited, and what they declare
wins: a language set in the config file is the default after a restart, whatever Settings
chose, and their targets show up in Settings locked. Settings → Export gives the changes as
a config file.

Everyone has a few things of their own there. A picture of themselves (Profile): it's cut
square and small in the browser, kept in the state file, and shown wherever they are, in
the Users tool and on the circles of who's here. Light or dark, which is kept in the browser
(the config's `theme` is only what a browser shows before it has chosen). And their
language, which changes the page in place.

### Themes

Besides `theme = "dark" | "light"`, you can change the colors of either theme:

```toml
[dark-theme]
frontground = "#e0e0e0"
background1 = "#1b2426"
background2 = "#202b2d"
background3 = "#2a3739"
primary     = "#2aa198"
secondary   = "#f06292"
tertiary    = "#b58900"
dark        = "#101618"
light       = "#f4f8f8"
```

All nine colors are needed, as `#rrggbb`.

## The desktop

On a computer, noodleOS works like a small desktop. Files and plugins open in windows with
a taskbar at the bottom. The **Home** tab in the sidebar is the desktop itself: pin any
file or folder there with **Add to Home** in its menu, and arrange the icons however you
like. Workspaces (bottom left) let you keep separate sets of windows.

To keep icons together, put them in a **box**, like a folder on a phone's home screen:
select several (drag a rectangle over them, or Ctrl-click), right-click and choose
**Put in a box**. Click a box to see what's in it; drop icons on it to add them, and drag
one out of the open box to put it back on the desktop. A selection also moves together.

Windows, Home icons and workspaces are synced. Open noodleOS in a second tab and you see
the same desktop; when login is configured, it also follows you to other devices. Each
window's title bar has a small badge saying whether it's local to the tab, synced, or
offline and catching up.

Everyone has a room of their own: their desktop, showing what they themselves may see
(nothing, for someone with no grants). People can also share one, in a **room** (the Users
tool, under Rooms). Everyone in a room has the same windows, Home and workspaces, changing
live for all of them. A room also grants access: an admin makes the room and says what it
grants, like a user's own grants, and whoever is in it may do that, besides what they may do
anyway. So what's pinned or open on the room's desktop is something everyone in it can
open. An admin adds people to a room, to as many rooms as they like; whoever was added goes
in and out when they want (the Rooms tab shows who is in each right now). Go back, and
you're in your own room as you left it, with your own grants only.

With login configured, you also see who else has the desktop open and where they are. Each
other person, tab or device is a small coloured circle on the taskbar; hover it for the
name, browser and place, click it to go there. The same circle sits on the title bar of
the window they have in front, and next to their workspace in the workspace list. It's
live only: nothing about it is stored.

This works without a central lock: every change carries a timestamp and the replicas
merge what they have, so edits made at the same time in two places both survive. The code
is in `js/workspace/` and `noodleos/server/NoodleOS/Server/WorkspaceDoc.hs`, if you're curious.

## Plugins

A plugin is JavaScript that the page runs. Put it in a file and load it with `plugin_js`
or `--plugin-js`, or add it in Settings → Plugins (kept in the state file): type it under
Add plugin, or drop its `.js` file on the tab. A dropped file is tried first, and refused
with the reason if it doesn't run or registers no usable plugin.

A plugin added in Settings is edited there too: Edit opens its code in an editor window,
where Try runs what you typed in your page only, and Save makes it the plugin's code for
everyone. Every code a plugin has had is kept as a version, known by the hash of its
content (the plugin's card shows the hash of its code now), and an earlier one can be
restored. A save says which hash it started from, and is refused if someone else saved
meanwhile.

A plugin registers itself, and says what it adds:

```js
window.noodleos.registerPlugin({
  name: 'Photopea',
  description: 'Edit images in Photopea',   // shown in Settings → Plugins

  // In the menu of every image
  contextMenu: [{ mime: 'image', label: 'Edit in Photopea', url: 'https://www.photopea.com#src={share_url}' }],

  // A button in the top bar while a single PDF is selected
  toolbar: [{ mime: 'application/pdf', label: 'Word count', script: (file, ui) => ui.notify(file.fileName) }],

  // What opening a matching file does, instead of the built-in viewer
  viewer: [{ mime: 'application/zip', script: (file, ui) => { /* open a window, list what's in it */ } }],

  // An icon on the Home desktop
  desktop: { label: 'Hello', icon: 'bx-wrench', run: (ui) => { const w = ui.window({ title: 'Hello' }); w.body.textContent = 'Hi!'; w.show(); } },
});
```

`mime` matches by prefix (`image` matches `image/png`). An empty `mime` puts a menu entry in
the menu you get by right-clicking empty space. An entry runs its `script`, called with the
file (`filePath`, `fileName`, `mimeType`) and `ui` (below), or opens its `url`. URLs can use
`{file_path}`, `{file_name}`, `{mime_type}` and `{share_url}`. `{share_url}` is a public
share link to the file, so the other site can download it; noodleOS reuses an existing link,
or asks you before creating one. Icons are [Boxicons](https://boxicons.com) class names.

A plugin can also be a **node**: a window with inputs and an output that you connect to
other nodes by dragging a cable between them, for example a text box feeding a word counter.

```js
window.noodleos.registerPlugin({
  name: 'Shout',
  description: 'Sends its input back in capitals.',   // shown in Settings → Plugins
  node: {
    inputs: [{ name: 'text', accepts: ['text'] }],
    output: { produces: 'text' },
    run(inputs, output, ui) {
      const win = ui.window({ title: 'Shout', width: 240, height: 120 });
      const out = document.createElement('pre');
      win.body.append(out);
      win.show();
      inputs.on('text', async (data) => {
        const loud = data.value.toUpperCase();
        out.textContent = loud;
        return { kind: 'text', value: loud };   // passed on to whatever is connected
      });
    },
  },
});
```

Values flowing between nodes have a `kind`: `file`, `text`, `json`, `buffer`, `stream` or
`signal`. A cable only connects to an input that accepts its kind.

JSON also has a `type` that says what it is, named `<plugin>.<what>`. An output declares it
(`output: { produces: 'json', type: 'runner.input' }`) and every JSON value it emits
carries it as `data.type`. An input can list the types it expects
(`{ name: 'players', accepts: ['json'], types: ['runner.input'] }`); leaving `types` out
means any JSON. Each JSON cable shows its type, and a cable into an input that expects
another type is still allowed, but drawn dashed in red.

The `ui` object gives a plugin:

| | |
| --- | --- |
| `ui.window({ title, width, height })` | A window: `body` (an element), `show()`, `close()` |
| `win.state(key, initial)` | A value saved with the window and synced across tabs and devices: `get()`, `set(v)`, `subscribe(cb)` |
| `win.text(key)` | Synced text that several people can edit at once without overwriting each other |
| `ui.notify(message, 'info' \| 'error')` | A notification |
| `ui.fetch(path, options)` | `fetch` against the noodleOS server |
| `ui.selectedFiles()` | Paths of the selected files |
| `ui.refresh()` | Reload the file list |
| `ui.open(kind, subject)` | Have a plugin that opens this kind of thing open it (false if none does) |

A plugin doesn't call another plugin: it asks for a kind of thing to be opened, and a
plugin that says it opens that kind does it. Neither knows the other, so either can be
replaced; when several open the same kind, each person chooses which.

```js
window.noodleos.registerPlugin({
  name: 'My editor',
  opens: [{ kind: 'plugin-script', label: 'My editor', run(script, ui) { /* … */ } }],
});
```

`plugin-script` is a plugin's code, to edit: `{ name, hash, source, run(source),
save(source) }`, where `run` tries code in this page only and `save` returns a promise. A
plugin that opens it can be chosen as the editor in Settings → Plugins, in place of the
one built in.

`win.state` keeps the last value written. `win.text` merges concurrent edits character by
character, for things like a shared notepad:

```js
const text = win.text('body');
textarea.value = text.get();
textarea.oninput = () => text.set(textarea.value);
text.subscribe((value, moveIndex) => {
  // Someone else edited it: keep the caret where it was.
  const [start, end] = [moveIndex(textarea.selectionStart), moveIndex(textarea.selectionEnd)];
  textarea.value = value;
  textarea.setSelectionRange(start, end);
});
```

If a plugin fails to load or throws, noodleOS shows the error instead of failing silently. Settings → Debug lists the
problems, and for an admin also the programs the server runs (backend and auth plugins):
whether each is running, and what it last printed. An error from one of those names the
plugin.

## Nix

The NixOS module runs one systemd service per entry in `services.noodleos`:

```nix
{
  inputs.noodleos.url = "github:ailrk/filehub";

  outputs = { nixpkgs, noodleos, ... }: {
    nixosConfigurations.myhost = nixpkgs.lib.nixosSystem {
      system = "x86_64-linux";
      modules = [
        noodleos.nixosModules.x86_64-linux.default
        {
          services.noodleos.home = {
            enable      = true;
            port        = 8080;
            fs          = [ "/srv/files" ];
            theme       = "dark";
            readonly    = false;
            environment = "/run/secrets/noodleos.env";   # AWS keys, AWS_ENDPOINT_URL, passwords, tokens
            configFile  = ./noodleos.toml;               # optional

            # Storage that isn't a folder on this machine: each kind is a
            # plugin, enabled the same way, with its targets beside it.
            s3.enable      = true;
            s3.targets     = [ { bucket = "photos"; } ];
            webdav.enable  = true;
            webdav.targets = [ { url = "https://cloud.example.com/remote.php/dav/files/alice"; username = "alice"; passwordEnv = "DAV_PASS"; } ];
            sftp.enable    = true;
            sftp.targets   = [ { host = "files.example.com"; folder = "/srv/files"; } ];
            gdrive.enable  = true;
            gdrive.targets = [ { credentials = "/var/lib/noodleos/gdrive.json"; } ];
          };
        }
      ];
    };
  };
}
```

The server and the storage plugins are separate packages: `noodleos`, and `noodleos-s3`,
`noodleos-webdav`, `noodleos-sftp` and `noodleos-gdrive` (`nix build .#noodleos-s3`, and
so on). The module's `<plugin>.enable` starts the plugin with the server, and
`<plugin>.targets` are its targets, with the same settings as in a config file (in Nix's
spelling: `passwordEnv`, `eventsQueue`, `cloudflareQueue`, `webhookTokenEnv`, …). A
plugin is given only the variables of `environment` it needs: those its targets name, and
for S3 the AWS ones; `<plugin>.env` adds to them. The SFTP package brings its own `ssh`.

`extraConfigs` adds more TOML files, and `plugins` lists JavaScript plugin files.
`backendPlugins` declares any other [backend plugin](#backend-plugins), whose targets go
in a config file.

## Docker

The image has the server and, unless you leave them out, the storage plugins: the same
separate programs as everywhere else.

```sh
docker build -t noodleos .                                   # the server and every plugin
docker build -t noodleos --build-arg PLUGINS="s3 webdav" .   # the server and these (of s3, webdav, sftp, gdrive)
docker build -t noodleos --build-arg PLUGINS="" .            # the server alone
```

A container starts every plugin its image has; `NOODLEOS_PLUGINS` names the ones to start
instead. What it keeps is in `/data`: put a volume there.

```sh
docker run -d --name noodleos -p 8080:8080 \
  -v noodleos-data:/data \
  -v /srv/files:/files -e NOODLEOS_FS="/files" \
  -e NOODLEOS_PLUGINS="s3 webdav" \
  -e AWS_ACCESS_KEY_ID -e AWS_SECRET_ACCESS_KEY -e AWS_ENDPOINT_URL \
  -e NOODLEOS_WEBDAV_PASSWORD \
  noodleos
```

| Variable | What it does |
|---|---|
| `NOODLEOS_PLUGINS` | The plugins to start, of those in the image (`"s3 webdav"`). Unset: all of them. Empty: none. |
| `NOODLEOS_FS` | Folders to serve, as they're mounted in the container (`"/files /photos"`) |
| `NOODLEOS_PLUGIN_ENV` | More variables to give the plugins, by name: a WebDAV target's own password variable, a webhook token |
| `NOODLEOS_PORT` | The port inside the container (8080) |
| `NOODLEOS_STATE` | The state file (`/data/noodleos.db`) |

A plugin sees only the variables it's given. The S3 plugin is given the AWS ones (and
`CLOUDFLARE_API_TOKEN`), the WebDAV plugin `NOODLEOS_WEBDAV_PASSWORD`; name any other in
`NOODLEOS_PLUGIN_ENV`.

Buckets, WebDAV folders and the rest are added in Settings → Storage, or in a config
file: every `*.toml` mounted in `/config` is read (`-v ./noodleos.toml:/config/noodleos.toml`).
The plugins are already declared; a config file needs only its `[[target]]`s. Anything
after the image name is passed to noodleOS as an option.

`/data` is also the home folder: the SFTP plugin's `ssh` looks for keys and known hosts in
`/data/.ssh`, and the S3 plugin for AWS's config files in `/data/.aws`. The container runs
as root unless you say otherwise (`--user`); then `/data` and the folders you mount must
be that user's to use.

## Development

noodleOS is written in Haskell (server, HTML rendering with htmx) and TypeScript (the
desktop). `nix develop` gives you GHC, cabal and TypeScript. You also need
[just](https://github.com/casey/just), and Node.js for the frontend tests.

```sh
just buildjs                 # compile the TypeScript into data/noodleos
just run                     # build and run with _cache/config.toml
cabal test all               # Haskell unit and integration tests
just test_js                 # frontend tests
```

The built JavaScript in `noodleos/data/noodleos` is checked in, because the server embeds it at
compile time. Run `just buildjs` after changing anything in `js/`.

The server is the `noodleos` package, in `noodleos/`, split into libraries by folder,
each built only on the ones before it:

- `prelude`: the prelude, the errors every layer raises, and what the state file looks
  like to them.
- `utils`: general-purpose pieces (paths, files, cache, locks, TOML).
- `storage`: where files are. The storage interface, the built-in storages, targets,
  backends, and the client side of backend plugins. It knows nothing of users, sessions
  or the web.
- `user`: who people are and what they may do. Accounts, how a password is checked,
  grants and what they allow, pictures. It knows nothing of sessions or the web; what it
  keeps, it's handed.
- `core`: sessions and everything bound to them (signing in, who's signed in, rooms), the
  environment, the state file's SQLite, routes, history, shared links.
- `templates` (HTML), `server` (request handlers and route guards), and `lib`
  (configuration and startup).

`app`, `test/unit`, `test/integration`, `benchmark`, and `data` (static files) sit beside them. Next to the package: `noodleos-sidecar` (the backend plugin protocol), `plugins/`
(official backend plugins), `examples/`, and the frontend in `js/`.

In GHCi (`cabal repl`), noodleOS runs from `noodleos/`: give paths from there, e.g.
`mainDev "--config=../_cache/config.toml"`.

## License

See [LICENSE](./LICENSE).
