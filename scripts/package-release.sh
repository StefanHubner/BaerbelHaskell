#!/usr/bin/env bash
set -euo pipefail
root=$(cd "$(dirname "$0")/.." && pwd)
frontend=${1:-}
cd "$root"
release_dir="$root/release"
if [[ -n "$frontend" ]]; then
  release_dir="$root/.portal-release"
fi
archive="$release_dir/baerbel-linux-x86_64.tar.gz"
source_status=$(git status --porcelain)
if [[ -n "$source_status" && -z "$frontend" ]]; then
  printf 'Commit or remove source changes before packaging.\n' >&2
  exit 2
fi
./scripts/prepare-build.sh
stack build --test --no-run-tests
install_root=$(stack path --local-install-root)
stage=$(mktemp -d)
trap 'rm -rf "$stage"' EXIT
mkdir -p "$stage/baerbel/bin" "$stage/baerbel/config" "$stage/baerbel/native" "$stage/baerbel/deploy" "$release_dir"
install -m 0755 "$install_root/bin/phone-assistant-server" "$stage/baerbel/bin/"
install -m 0755 "$install_root/bin/phone-assistant-gmail-auth" "$stage/baerbel/bin/"
install -m 0755 "$install_root/bin/asteriskconfig" "$stage/baerbel/bin/"
strip "$stage/baerbel/bin/phone-assistant-server" "$stage/baerbel/bin/phone-assistant-gmail-auth" "$stage/baerbel/bin/asteriskconfig"
install -m 0644 config/global.yaml config/phone-numbers.json config/users.sql "$stage/baerbel/config/"
install -d "$stage/baerbel/config/instructions"
install -m 0644 config/instructions/*.yaml "$stage/baerbel/config/instructions/"
install -m 0644 scripts/migrate-users.py deploy/file-storage.yaml "$stage/baerbel/deploy/"
install -d "$stage/baerbel/config/asterisk" "$stage/baerbel/config/tools"
install -m 0644 config/tools/*.yaml "$stage/baerbel/config/tools/"
install -m 0644 config/asterisk/*.conf.in "$stage/baerbel/config/asterisk/"
cp -r native/licenses "$stage/baerbel/native/"
install -m 0644 deploy/phone-assistant.service deploy/phone-assistant.logrotate "$stage/baerbel/deploy/"
install -D -m 0644 deploy/asterisk/account-entry.conf.in "$stage/baerbel/deploy/asterisk/account-entry.conf.in"
install -m 0644 scripts/render-asterisk-accounts.py "$stage/baerbel/deploy/asterisk/"
if [[ -n "$frontend" ]]; then
  mkdir "$stage/baerbel/frontend"
  cp -r -- "$frontend"/{index.html,register.html,login.html,account.html,admin.html,checkout-return.html,application,designs,de} "$stage/baerbel/frontend/"
  rm -rf -- "$stage/baerbel/frontend/designs/"{desk.html,desk.js,desk.css}  # the design desk is for development only
fi
{
  git rev-parse HEAD
  if [[ -n "$source_status" ]]; then
    printf 'baerbel_worktree=modified\n'
  fi
  ghc --numeric-version
  stack --numeric-version
  uname -m
  getconf GNU_LIBC_VERSION
  env -u LD_PRELOAD ldd "$stage/baerbel/bin/phone-assistant-server"
} > "$stage/baerbel/BUILD.txt"
tar -C "$stage" -czf "$archive" baerbel
sha256sum "$archive"
