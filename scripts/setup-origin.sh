#!/bin/sh
# Nginx origin for CloudFront at origin.baerbel.io; the pre-alpha password guards all but the landing page.
# Run from the workstation with `make -C baerbel origin`; safe to repeat.
set -eu
umask 077
here=$(dirname "$0")
stamp=$(date +%Y%m%d%H%M%S)
passwords=/etc/nginx/baerbel.htpasswd

# Install one conf.d file and reload; take it out again if Nginx rejects it.
install_vhost() {
  install -m 0644 "$here/$1" /etc/nginx/conf.d/
  if ! nginx -t; then
    rm -f "/etc/nginx/conf.d/$1"
    exit 1
  fi
  systemctl reload nginx
}

echo "== 1. Back up the Nginx and Let's Encrypt configuration"
tar -czf "/root/nginx-letsencrypt-$stamp.tar.gz" -C /etc nginx letsencrypt

echo "== 2. Pre-alpha password file (bcrypt)"
if [ ! -s "$passwords" ]; then
  printf 'Username for the shared pre-alpha login: '
  read -r user
  htpasswd -B -c "$passwords" "$user"
fi
chown root:www-data "$passwords"
chmod 0640 "$passwords"

echo "== 3. Port-80 vhost for the certificate challenge"
install_vhost baerbel-origin-http.conf

echo "== 4. Certificate for origin.baerbel.io (renewed by certbot.timer)"
[ -d /etc/letsencrypt/live/origin.baerbel.io ] ||
  certbot certonly --nginx -d origin.baerbel.io --deploy-hook "systemctl reload nginx"

echo "== 5. HTTPS vhost"
install_vhost baerbel-origin.conf
echo "== Done. Without a password, https://origin.baerbel.io/ answers 200 and the portal pages 401."
