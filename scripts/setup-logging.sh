#!/bin/sh
# One-off miniserver setup: readable logs for stefan without sudo.
# Run on the miniserver: sudo sh setup-logging.sh
set -eu

LAN=192.168.50.0/24
AA="81.187.30.110/31 81.187.30.112/29 90.155.3.0/24 90.155.103.0/24"
TELEMATICA=176.123.55.10/32
STAMP=$(date +%Y%m%d%H%M%S)

echo "== 1. Asterisk logger: journal (with dialplan steps) + messages.log"
cp -p /etc/asterisk/logger.conf "/etc/asterisk/logger.conf.$STAMP"
cat > /etc/asterisk/logger.conf <<'EOF'
[general]
dateformat=%F %T

[logfiles]
; Journal: journalctl -u asterisk (verbose 3 shows each dialplan step).
syslog.local0 => notice,warning,error,verbose(3)
; Kept for scripts/account-incident.py.
messages.log => notice,warning,error
EOF
chown asterisk:asterisk /etc/asterisk/logger.conf
chmod 640 /etc/asterisk/logger.conf
asterisk -rx 'logger reload'

echo "== 2. Disable unused RADIUS modules (radcli noise)"
for mod in cdr_radius.so cel_radius.so; do
  grep -q "^noload => $mod" /etc/asterisk/modules.conf \
    || echo "noload => $mod" >> /etc/asterisk/modules.conf
  asterisk -rx "module unload $mod" || true
done

echo "== 3. Read access to Asterisk files"
setfacl -R -m u:stefan:rX /var/log/asterisk
setfacl -R -d -m u:stefan:rX /var/log/asterisk

echo "== 4. Firewall: SIP 5060 only from LAN, A&A and Telematica; all else unchanged"
ufw default allow incoming
for src in $LAN $AA $TELEMATICA; do
  ufw allow proto udp from "$src" to any port 5060 comment 'SIP'
  ufw allow proto tcp from "$src" to any port 5060 comment 'SIP'
done
ufw deny 5060 comment 'SIP scanners'
ufw --force enable
ufw status numbered

echo "== Done. Check with: journalctl -u asterisk -u phone-assistant -u baerbel-portal -f"
