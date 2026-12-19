default:
  @just --list


build:
    cd noodleos && cabal2nix . > default.nix
    cd noodleos-sidecar && cabal2nix . > default.nix
    cd plugins/gdrive && cabal2nix . > default.nix
    cd plugins/sftp && cabal2nix . > default.nix
    cd plugins/webdav && cabal2nix . > default.nix
    cd plugins/s3 && cabal2nix . > default.nix
    nix build


# The Google Drive backend plugin (optional: noodleOS doesn't need it).
build_gdrive:
    nix build .#noodleos-gdrive


buildjs:
    #!/usr/bin/env bash
    rm -rf noodleos/data/noodleos
    pushd js/ && just build_with_external && popd
    mv -fT js/dist/ noodleos/data/noodleos


vis:
    hp2ps -c -M noodleos.hp
    ps2pdf noodleos.ps


clean:
    cabal clean
    rm -f noodleos.hp
    rm -f noodleos.ps
    rm -f noodleos.pdf
    rm -f noodleos.prof
    rm -f noodleos.aux


watch: buildjs
  ghcid -c "cabal --flags=debug repl noodleos:lib:noodleos noodleos:lib:noodleos-core noodleos:lib:noodleos-storage noodleos:lib:noodleos-user noodleos:lib:noodleos-server noodleos:lib:noodleos-templates noodleos:lib:noodleos-utils"


repl: buildjs
  cabal repl all


run: buildjs
  just buildjs
  cabal run --flags=DEBUG exe:noodleos -- --config _cache/config.toml +RTS -s -RTS


test_integration:
  ghcid -c "cabal repl noodleos_test_integration noodleos"  -T "Main.main" -W


test_unit:
  ghcid -c "cabal repl noodleos_test_unit noodleos"  -T "Main.main" -W


# Frontend tests (no npm dependencies). Type-checks, then runs them with Node's
# built-in runner. Reproduce a property failure with PROP_SEED=<seed>.
test_js:
  cd js && tsc -p tsconfig.test.json && node --test test/*.test.ts

alias testjs := test_js

# Regenerate the merge fixtures shared by the JS and Haskell tests (after changing the merge).
gen_merge_fixtures:
  node js/test/fixtures/merge-fixtures.ts > js/test/fixtures/workspace-merge.json


release: build
  #!/usr/bin/env bash
  set -euo pipefail

  # Configuration
  APP_NAME="noodleos"
  DIST_DIR="release"
  SOURCE_BIN="result/bin/$APP_NAME"

  # Dynamic Architecture Detection
  OS=$(uname -s | tr '[:upper:]' '[:lower:]')
  ARCH=$(uname -m)

  # Standardize arch names
  PLATFORM="${OS}-${ARCH}"

  # Get version from cabal file or fallback to 'latest'
  VERSION=$(grep -m 1 "^version:" *.cabal | awk '{print $2}' || echo "latest")
  ASSET_NAME="${APP_NAME}-${VERSION}-${PLATFORM}"

  echo "Blocking for platform: $PLATFORM (Version: $VERSION)"

  # Cleanup and Setup
  rm -rf "$DIST_DIR"
  mkdir -p "$DIST_DIR"

  if [ ! -f "$SOURCE_BIN" ]; then
      echo "Error: Binary not found at $SOURCE_BIN. Did you run 'nix build'?"
      exit 1
  fi

  # Stamp with git-rev
  git rev-parse --short HEAD > "$DIST_DIR/git-rev"

  # Prepare Binary
  cp "$SOURCE_BIN" "$DIST_DIR/$APP_NAME"
  chmod +x "$DIST_DIR/$APP_NAME"

  # Create Archive
  echo "Creating tarball: ${ASSET_NAME}.tar.gz"

  # Build list of extra files if they exist
  EXTRA_FILES=""
  [ -f "LICENSE" ] && EXTRA_FILES+=" LICENSE"
  [ -f "README.md" ] && EXTRA_FILES+=" README.md"
  EXTRA_FILES+=" git-rev"

  for f in $EXTRA_FILES; do
    if [ -f "$f" ]; then
      cp "$f" "$DIST_DIR/"
      FILES_TO_PACK+=("$f")
    fi
  done

  tar -czvf "$DIST_DIR/${ASSET_NAME}.tar.gz" \
      -C "$DIST_DIR" "$APP_NAME" \
      $EXTRA_FILES

  # Generate Checksum
  (cd "$DIST_DIR" && sha256sum "${ASSET_NAME}.tar.gz" > "${ASSET_NAME}.tar.gz.sha256")

  echo "---------------------------------------"
  echo "Release ready in ./$DIST_DIR:"
  ls -lh "$DIST_DIR/${ASSET_NAME}.tar.gz"*
