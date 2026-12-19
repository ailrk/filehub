#!/bin/sh
# Starts noodleOS in a container, with the storage plugins asked for.
#
#   NOODLEOS_PLUGINS     the plugins to start, of those in the image: "s3 webdav".
#                        Unset: every plugin the image has. Empty: none.
#   NOODLEOS_PLUGIN_ENV  more environment variables to give the plugins, by name
#                        (a WebDAV target's own password variable, a webhook token).
#   NOODLEOS_FS          folders to serve, as mounted: "/files /photos".
#   NOODLEOS_PORT        the port (8080).
#   NOODLEOS_STATE       the state file (/data/noodleos.db: keep /data on a volume).
#
# Every *.toml in /config is read as a config file (targets, logins, and so
# on); targets can also be added in Settings. Arguments are passed on to noodleOS.
#
# A plugin sees only the variables it's given: what it's known to need
# (`needs`), and those named in NOODLEOS_PLUGIN_ENV.
set -eu

bin=/usr/local/bin

# The plugins in this image.
have() {
  for program in "$bin"/noodleos-*; do
    name=${program#"$bin"/noodleos-}
    [ -x "$program" ] && [ "$name" != entrypoint ] && printf '%s ' "$name"
  done
}

# The variables each plugin is known to need.
needs() {
  case $1 in
    s3)     echo "AWS_ACCESS_KEY_ID AWS_SECRET_ACCESS_KEY AWS_SESSION_TOKEN AWS_ENDPOINT_URL AWS_REGION AWS_DEFAULT_REGION CLOUDFLARE_API_TOKEN" ;;
    webdav) echo "NOODLEOS_WEBDAV_PASSWORD" ;;
    *)      echo "" ;;
  esac
}

# "A B" as a TOML list: "A", "B"
listed() {
  sep=
  for item in "$@"; do printf '%s"%s"' "$sep" "$item"; sep=', '; done
}

plugins=${NOODLEOS_PLUGINS-$(have)}
config=$(mktemp /tmp/noodleos-plugins.XXXXXX)

for plugin in $plugins; do
  if [ ! -x "$bin/noodleos-$plugin" ]; then
    echo "noodleos: this image has no \"$plugin\" plugin (it has: $(have | sed 's/ $//'))" >&2
    exit 1
  fi
  # shellcheck disable=SC2046 # the names are words
  {
    printf '\n[[backend_plugin]]\n'
    printf 'type    = "%s"\n' "$plugin"
    printf 'command = ["%s"]\n' "$bin/noodleos-$plugin"
    printf 'env     = [%s]\n' "$(listed $(needs "$plugin") ${NOODLEOS_PLUGIN_ENV-})"
  } >> "$config"
done

set -- --config "$config" "$@"
for file in /config/*.toml; do
  [ -e "$file" ] && set -- --config "$file" "$@"
done
for folder in ${NOODLEOS_FS-}; do
  set -- --fs "$folder" "$@"
done

exec "$bin/noodleos" --port "${NOODLEOS_PORT:-8080}" --state "${NOODLEOS_STATE:-/data/noodleos.db}" "$@"
