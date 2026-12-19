# syntax=docker/dockerfile:1
#
# noodleOS in a container: the server, and the storage plugins that come with
# it (each a program of its own, as everywhere else).
#
#   docker build -t noodleos .                                   # the server and every plugin
#   docker build -t noodleos --build-arg PLUGINS="s3 webdav" .   # the server and these
#   docker build -t noodleos --build-arg PLUGINS="" .            # the server alone
#
# Which of the plugins in the image a container starts, and with what, is
# docker/entrypoint.sh's to say (NOODLEOS_PLUGINS, and the README's "Docker").

# ---- Build: Nix builds each program; what they need to run is gathered -------
FROM nixos/nix:latest AS build

# The plugins to put in the image: any of s3, webdav, sftp, gdrive.
ARG PLUGINS="s3 webdav sftp gdrive"

WORKDIR /src
COPY . .

RUN set -eu; \
    wanted=".#noodleos"; \
    for plugin in $PLUGINS; do wanted="$wanted .#noodleos-$plugin"; done; \
    nix --extra-experimental-features "nix-command flakes" build --no-link --print-out-paths $wanted > /tmp/built; \
    mkdir -p /image/nix/store /image/usr/local/bin; \
    # Each program, with everything in the store it runs with (the SFTP plugin's ssh among it).
    cp -a $(nix-store --query --requisites $(cat /tmp/built)) /image/nix/store/; \
    for out in $(cat /tmp/built); do ln -s "$out"/bin/* /image/usr/local/bin/; done

# ---- Run: a small base for certificates and time zones; the programs bring the rest
FROM alpine:3.21

RUN apk add --no-cache ca-certificates tzdata

COPY --from=build /image/ /
COPY docker/entrypoint.sh /usr/local/bin/noodleos-entrypoint

# What noodleOS keeps (settings made in the UI, sessions, the index of names),
# and its home: where the SFTP plugin's ssh looks for keys and known hosts,
# and the S3 plugin for AWS's config files.
ENV NOODLEOS_PORT=8080 \
    NOODLEOS_STATE=/data/noodleos.db \
    HOME=/data
VOLUME /data
EXPOSE 8080

ENTRYPOINT ["/usr/local/bin/noodleos-entrypoint"]
