#!/usr/bin/env bash
set -euo pipefail
root=$(cd "$(dirname "$0")/.." && pwd)
action=$1
account=${OUTBOUND_SIP_ACCOUNT:-}
target=stefan@192.168.50.83
work=/home/stefan/.cache/baerbel-hs/deploy
site="$root/config/asterisk.yaml"
if [[ "$action" == portal-session ]]; then
  umask 077
  traces="$root/.portal-release/portal-trace.jsonl"
  mkdir -p "${traces%/*}"
  printf 'Open https://baerbel.io. Portal traces go to %s. Press Ctrl+C to close.\n' "$traces"
  exec ssh -T -- "$target" \
    'exec tail --pid="$PPID" -n 200 -F /var/lib/phone-assistant/portal-trace.jsonl' >> "$traces"
fi
archive_name=baerbel-linux-x86_64.tar.gz
archive="$root/release/$archive_name"
if [[ "$action" == stage-portal ]]; then
  archive="$root/.portal-release/$archive_name"
  [[ -s "$archive" ]] || { printf 'The portal release needs to be built with make stage first.\n' >&2; exit 1; }
fi
if [[ "$action" == install-account-routing && ! -s "$site" ]]; then
  printf 'Create config/asterisk.yaml with the private settings for this site.\n' >&2
  exit 1
fi
# Stage and activate the portal locally when run on the miniserver.
addresses=" $(hostname -I) "
case "$addresses:$action" in
  *" 192.168.50.83 "*:install|*" 192.168.50.83 "*:stage-portal)
    install -d -m 0700 "$work"
    install -m 0644 "$root/scripts/remote-deploy.sh" "$root/scripts/prepare-user-config.py" "$work/"
    install -m 0644 "$archive" "$work/release.tar.gz"
    exec bash "$work/remote-deploy.sh" prepare
    ;;
  *" 192.168.50.83 "*:activate-portal)
    exec sudo bash "$work/remote-deploy.sh" "$action" "$account"
    ;;
esac

case "$action" in
  install|stage-portal)
    ssh -- "$target" "mkdir -p -m 0700 '$work'"
    scp -- "$root/scripts/remote-deploy.sh" "$root/scripts/prepare-user-config.py" "$target:$work/"
    scp -- "$archive" "$target:$work/release.tar.gz"
    ssh -- "$target" "bash '$work/remote-deploy.sh' prepare"
    ;;
  install-account-routing)
    if [[ -x /usr/sbin/asterisk ]]; then
      install -d -m 0700 "$work"
      install -m 0644 "$root/scripts/remote-deploy.sh" "$work/remote-deploy.sh"
      exec sudo bash "$work/remote-deploy.sh" install-account-routing "$site"
    fi
    ssh -- "$target" "mkdir -p -m 0700 '$work' && umask 077 && touch '$work/asterisk-source.yaml'"
    scp -- "$root/scripts/remote-deploy.sh" "$target:$work/"
    scp -- "$site" "$target:$work/asterisk-source.yaml"
    ssh -t -- "$target" "sudo bash '$work/remote-deploy.sh' install-account-routing '$work/asterisk-source.yaml'"
    ;;
  archive-legacy)
    scp -- "$root/scripts/remote-deploy.sh" "$target:$work/"
    ssh -- "$target" "bash '$work/remote-deploy.sh' archive-legacy-state"
    ssh -t -- "$target" "sudo bash '$work/remote-deploy.sh' archive-legacy-env"
    ;;
  origin)
    scp -- "$root/scripts/setup-origin.sh" "$root/config/nginx/baerbel-origin-http.conf" \
      "$root/config/nginx/baerbel-origin.conf" "$target:$work/"
    ssh -t -- "$target" "sudo sh '$work/setup-origin.sh'"
    ;;
  trace-carrier)
    scp -- "$root/scripts/trace-carrier.py" "$target:$work/baerbel-sip-capture.py"
    ssh -t -- "$target" "sudo python3 '$work/baerbel-sip-capture.py'"
    ;;
  rollback-accounts)
    scp -- "$root/scripts/remote-deploy.sh" "$root/scripts/account-incident.py" "$target:$work/"
    ssh -t -- "$target" "sudo bash '$work/remote-deploy.sh' rollback-accounts"
    ;;
  activate-portal) ssh -t -- "$target" "sudo bash '$work/remote-deploy.sh' '$action' ${account@Q}" ;;
  activate|activate-accounts|rollback) ssh -t -- "$target" "sudo bash '$work/remote-deploy.sh' '$action'" ;;
esac
