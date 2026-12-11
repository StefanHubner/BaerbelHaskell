#!/usr/bin/env bash
set -euo pipefail
action=$1
work=$(cd "$(dirname "$0")" && pwd)
prefix=/home/stefan/apps/baerbel
service=phone-assistant.service
portal_service=baerbel-portal.service
portal_unit="/etc/systemd/system/$portal_service"
backup_timer=baerbel-backup.timer
backup_unit=/etc/systemd/system/baerbel-backup
override=/etc/systemd/system/phone-assistant.service.d/zz-baerbel-haskell.conf
global_config=/etc/phone-assistant/global.yaml
pbx_config=/etc/phone-assistant/asterisk.yaml
pbx_directory=/etc/asterisk
# Root's own database role works as the service user's role, so root and the service share the tables.
database='dbname=baerbel'

prepare_release() {
  local digest release stage
  digest=$(sha256sum "$work/release.tar.gz")
  digest=${digest%% *}
  release="$prefix/releases/$digest"
  mkdir -p "$prefix/releases"
  if [[ ! -d "$release" ]]; then
    stage=$(mktemp -d "$prefix/releases/.incoming.XXXXXXXX")
    tar --no-same-owner --no-same-permissions -xzf "$work/release.tar.gz" -C "$stage"
    mv "$stage/baerbel" "$release"
    rmdir "$stage"
  fi
  install_config_assets "$release" "$work"
  env -u LD_PRELOAD ldd "$release/bin/phone-assistant-server" "$release/bin/asteriskconfig"
  "$release/bin/phone-assistant-server" --merge-config "$release/config/global.yaml" "$global_config" "$work/global.yaml"
  "$release/bin/phone-assistant-server" --check "$work/global.yaml"
  ln -sfn "releases/$digest" "$prefix/staged"
  printf 'Prepared and checked release: %s\nThe running service has not changed.\n' "$release"
}

install_config_assets() {
  local release=$1 target=$2
  install -d -m 0755 "$target/tools" "$target/instructions" || return
  install -m 0644 "$release/config/phone-numbers.json" "$release/config/schema.sql" "$target/" || return
  install -m 0644 "$release/config/instructions/"*.yaml "$target/instructions/" || return
  install -m 0644 "$release/config/tools/"*.yaml "$target/tools/"
}

require_idle() {
  local channels
  channels=$(asterisk -rx 'core show channels concise') || return
  asterisk -rx 'core show uptime' | grep -F 'System uptime:' >/dev/null || return
  [[ -z "$channels" ]] || { printf 'Asterisk has active calls; the service was not restarted.\n' >&2; return 1; }
}

install_unit() {
  local destination=$1 unit status=0
  unit=$(mktemp) || return
  cat > "$unit" && install -D -m 0644 "$unit" "$destination" || status=$?
  rm -- "$unit"
  return "$status"
}

# A daily SQL dump of the database, kept in the service user's private state directory.
install_backup() {
  local release=$1 service_user=$2
  install_unit "$backup_unit.service" <<UNIT || return
[Unit]
Description=Bärbel database backup

[Service]
Type=oneshot
User=$service_user
StateDirectory=phone-assistant/backups
StateDirectoryMode=0700
UMask=0077
ExecStart=$release/bin/backup-database.sh $database %S/phone-assistant/backups
UNIT
  install_unit "$backup_unit.timer" <<UNIT || return
[Unit]
Description=Daily Bärbel database backup

[Timer]
OnCalendar=daily
Persistent=true

[Install]
WantedBy=timers.target
UNIT
  systemctl daemon-reload || return
  systemctl enable --now "$backup_timer"
}

activate_release() {
  local release service_user
  require_idle || return
  release=$(readlink -e "$prefix/staged") || return
  service_user=$(systemctl show "$service" --property=User --value) || return
  install_config_assets "$release" "${global_config%/*}" || return
  runuser -u "$service_user" -- "$release/bin/phone-assistant-server" --check "$work/global.yaml" || return
  install -m 0600 -o "$service_user" -g "$service_user" "$work/global.yaml" "$global_config" || return
  install_unit "$override" <<UNIT || return
# Managed by the Bärbel deployment.
[Service]
WorkingDirectory=$release
ExecStart=
ExecStart=$release/bin/phone-assistant-server $global_config
UNIT
  install_backup "$release" "$service_user" || return
  systemctl restart "$service" || return
  verify_service "$release/bin/phone-assistant-server"
}

activate_prepared() {
  local release backup status installer
  [[ -f "$global_config" && -f "$pbx_config" ]] || {
    printf 'The installed global and Asterisk configuration are required.\n' >&2
    return 1
  }
  release=$(readlink -e "$prefix/staged") || return
  installer="$release/bin/asteriskconfig"
  require_idle || return
  backup=$(mktemp -d /var/backups/baerbel-asterisk.XXXXXXXX) || return
  cp -a "$global_config" "$override" "$backup/" || return
  systemctl stop "$service" || return
  if ! status=$("$installer" install "$pbx_config" "$database" "$release/config/asterisk" "$backup/asterisk"); then
    systemctl start "$service"
    return 1
  fi
  printf '%s\n' "$status"
  if activate_release; then
    if [[ "$status" == "Asterisk configuration already current." ]]; then
      rm -f -- "$backup/global.yaml" "$backup/zz-baerbel-haskell.conf"
      rmdir -- "$backup"
    fi
    return 0
  fi
  systemctl stop "$service"
  if [[ "$status" == "Asterisk configuration updated." ]]; then
    "$installer" restore "$pbx_directory" "$backup/asterisk"
  fi
  cp -a "$backup/global.yaml" "$global_config"
  cp -a "$backup/zz-baerbel-haskell.conf" "$override"
  systemctl daemon-reload
  systemctl start "$service"
  return 1
}

activate_portal() {
  local account=$1 release service_user port
  release=$(readlink -e "$prefix/staged") || return
  [[ -f "$release/frontend/index.html" && -f "$release/frontend/application/portal.js" ]] || {
    printf 'The staged release needs the portal frontend from make stage.\n' >&2
    return 1
  }
  [[ -f "$global_config" ]] || {
    printf 'The Bärbel installation is required for the portal.\n' >&2
    return 1
  }
  port=$("$release/bin/phone-assistant-server" --portal-port "$work/global.yaml") || return
  service_user=$(systemctl show "$service" --property=User --value) || return
  if [[ -n "$account" ]]; then
    runuser -u "$service_user" -- "$release/bin/phone-assistant-server" --set-outbound-sip "$work/global.yaml" "$account" || return
  fi
  activate_prepared || return
  install_unit "$portal_unit" <<UNIT || return
[Unit]
Description=Bärbel registration portal
Wants=network-online.target
After=network-online.target

[Service]
User=$service_user
WorkingDirectory=$release
ExecStart=$release/bin/phone-assistant-server --portal $global_config $release/frontend
Restart=on-failure
RestartSec=3s
UMask=0077

[Install]
WantedBy=multi-user.target
UNIT
  systemctl daemon-reload || return
  systemctl enable "$portal_service" || return
  systemctl restart "$portal_service" || return
  curl --fail --silent --show-error --output /dev/null --max-time 5 \
    --retry 5 --retry-connrefused --retry-delay 1 "http://127.0.0.1:$port/api/registration-options" || return
  systemctl is-active --quiet "$portal_service" || return
  printf 'Portal is ready at http://127.0.0.1:%s on the miniserver.\n' "$port"
}

install_account_routing() {
  local source=$1 release backup result group
  release=$(readlink -e "$prefix/staged") || return
  group=$(systemctl show "$service" --property=Group --value) || return
  install_pbx_directories "$group" || return
  backup=$(mktemp -d /var/backups/baerbel-asterisk.XXXXXXXX) || return
  if ! stage_pbx_source "$source" "$backup"; then
    return 1
  fi
  if ! result=$("$release/bin/asteriskconfig" install "$pbx_config" "$database" "$release/config/asterisk" "$backup/asterisk"); then
    restore_pbx_source "$backup"
    return 1
  fi
  printf '%s\n' "$result"
  if [[ "$source" == "$work/asterisk-source.yaml" ]]; then rm -f -- "$source"; fi
  rmdir -- "$backup" 2>/dev/null || true
  if [[ "$result" == "Asterisk configuration updated." ]] && systemctl is-active --quiet "$service"; then
    systemctl restart "$service" || return
    verify_service
  fi
}

install_pbx_directories() {
  local group=$1 recordings=/var/lib/phone-assistant-call-recordings events=/var/lib/phone-assistant-incoming-events
  [[ -d "$recordings" ]] || install -d -o asterisk -g "$group" -m 2750 "$recordings" || return
  [[ -d "$events" ]] || install -d -o asterisk -g "$group" -m 2750 "$events"
}

stage_pbx_source() {
  local source=$1 backup=$2
  cmp -s "$source" "$pbx_config" && return 0
  if [[ -f "$pbx_config" ]]; then
    cp -a -- "$pbx_config" "$backup/asterisk.yaml" || return
  fi
  install -D -m 0600 -- "$source" "$pbx_config" && touch "$backup/site-changed"
}

restore_pbx_source() {
  local backup=$1
  [[ -f "$backup/site-changed" ]] || return 0
  if [[ -f "$backup/asterisk.yaml" ]]; then
    cp -a -- "$backup/asterisk.yaml" "$pbx_config"
  else
    rm -f -- "$pbx_config"
  fi
}

verify_service() {
  local expected=${1:-} first_pid current_pid
  first_pid=$(systemctl show "$service" --property=MainPID --value)
  verify_running "$expected" "$first_pid" || return
  sleep 3
  current_pid=$(systemctl show "$service" --property=MainPID --value)
  [[ "$current_pid" == "$first_pid" ]] || { printf 'Assistant restarted during startup verification.\n' >&2; return 1; }
  verify_running "$expected" "$current_pid" || return
  systemctl --no-pager show "$service" --property=ExecStart --property=MainPID
  printf 'Process checks passed; real call behavior has not been exercised.\n'
}

verify_running() {
  local expected=${1:-} pid=$2 executable
  systemctl is-active "$service" || return
  systemctl is-active asterisk.service || return
  [[ "$pid" =~ ^[1-9][0-9]*$ ]] || { printf 'Assistant has no running main process.\n' >&2; return 1; }
  executable=$(readlink -e "/proc/$pid/exe")
  [[ -z "$expected" || "$executable" == "$expected" ]] || { printf 'Assistant is not running the staged executable.\n' >&2; return 1; }
  printf 'Running executable: %s\n' "$executable"
}

case "$action" in
  prepare) prepare_release ;;
  activate) activate_prepared ;;
  activate-portal) activate_portal "${2:-}" ;;
  install-account-routing) install_account_routing "$2" ;;
esac
