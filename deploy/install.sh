#!/usr/bin/env bash
# Installs or updates the RunInformath server on Ubuntu (22.04 or 24.04): the
# program, built here with stack (or given with --binary), runs as a systemd
# service with few rights, behind nginx with HTTPS from Let's Encrypt.
#
# In the unpacked archive of deploy/pack.sh, as root:
#
#   sudo informath/deploy/install.sh --domain=informath.example.org --email=you@example.org
#
# Options:
#   --domain=<name>     the server's address (DNS must point to this machine), required
#   --email=<address>   for Let's Encrypt's notices, required unless --no-tls
#   --no-tls            only HTTP (e.g. to try it, or with TLS made elsewhere)
#   --binary=<file>     a RunInformath built on another Ubuntu machine: no build here
#   --no-firewall       leave the firewall (ufw) as it is
#   --port=<int>        the port of the server on this machine, default 8080
#
# The server's flags are in /etc/default/informath, written at the first install
# only. Run again with a new archive to update; see deploy/README.md.
set -euo pipefail

DOMAIN= EMAIL= TLS=yes BINARY= FIREWALL=yes PORT=8080
for a in "$@"; do
  case "$a" in
    --domain=*) DOMAIN=${a#*=} ;;
    --email=*) EMAIL=${a#*=} ;;
    --no-tls) TLS=no ;;
    --binary=*) BINARY=$(realpath "${a#*=}") ;;
    --no-firewall) FIREWALL=no ;;
    --port=*) PORT=${a#*=} ;;
    *) sed -n '2,24p' "$0"; exit 2 ;;
  esac
done
fail() { echo "install.sh: $*" >&2; exit 1; }
[ "$(id -u)" = 0 ] || fail "run it as root (sudo)"
[[ "$DOMAIN" =~ ^[A-Za-z0-9.-]+$ ]] || fail "--domain=<name> is needed (letters, digits, dots, hyphens)"
[[ "$PORT" =~ ^[0-9]+$ ]] || fail "--port: not a number: $PORT"
[ "$TLS" = no ] || [ -n "$EMAIL" ] || fail "--email=<address> is needed for Let's Encrypt (or --no-tls)"
[ -z "$BINARY" ] || [ -x "$BINARY" ] || fail "--binary: not an executable: $BINARY"
. /etc/os-release
[ "${ID:-}" = ubuntu ] || echo "warning: made for Ubuntu, this is ${PRETTY_NAME:-unknown}" >&2

SRC=$(cd "$(dirname "$0")/.." && pwd)
[ -f "$SRC/share/InformathFull.pgf" ] || fail "no share/InformathFull.pgf in $SRC: use the archive of deploy/pack.sh"
PREFIX=/opt/informath
step() { echo; echo "== $*"; }

step "packages"
export DEBIAN_FRONTEND=noninteractive
apt-get update -q
apt-get install -y -q nginx curl ca-certificates rsync
[ "$TLS" = no ] || apt-get install -y -q certbot python3-certbot-nginx
[ "$FIREWALL" = no ] || apt-get install -y -q ufw
[ -n "$BINARY" ] || apt-get install -y -q build-essential libgmp-dev zlib1g-dev libffi-dev \
                                         libncurses-dev pkg-config git xz-utils

step "the program"
install -d -m 755 "$PREFIX" "$PREFIX/bin"
if [ -n "$BINARY" ]; then
  install -m 755 "$BINARY" "$PREFIX/bin/RunInformath.new"
else
  # built by a user of its own, in /opt/informath/build (stack keeps GHC and the
  # libraries in its home: some GB; the first build takes long, and needs 4 GB of memory)
  id informath-build >/dev/null 2>&1 ||
    useradd --system --create-home --home-dir "$PREFIX/build" --shell /usr/sbin/nologin informath-build
  if ! command -v stack >/dev/null; then
    curl -sSL https://get.haskellstack.org/ | sh
  fi
  rsync -a --delete --exclude .stack-work "$SRC/" "$PREFIX/build/src/"
  chown -R informath-build: "$PREFIX/build"
  sudo -u informath-build -H bash -c "cd '$PREFIX/build/src' && \
    stack build --install-ghc informath:exe:RunInformath --copy-bins --local-bin-path '$PREFIX/build/bin'"
  install -m 755 "$PREFIX/build/bin/RunInformath" "$PREFIX/bin/RunInformath.new"
fi

step "the files that the server reads"
# owned by root, readable by all: the service can only read them
install -d -m 755 "$PREFIX/app"
mkdir -p "$SRC/tables"
rsync -a --delete --chown=root:root --chmod=D755,F644 "$SRC/share" "$SRC/web" "$SRC/tables" "$PREFIX/app/"
cp "$SRC/deploy/VERSION" "$PREFIX/app/VERSION" 2>/dev/null || true
mv "$PREFIX/bin/RunInformath.new" "$PREFIX/bin/RunInformath"

step "the server's flags: /etc/default/informath"
if [ "$TLS" = yes ]; then URL=https://$DOMAIN; else URL=http://$DOMAIN; fi
if [ ! -f /etc/default/informath ]; then
  TABLES=$(ls "$PREFIX"/app/share/*.dkgf "$PREFIX"/app/tables/*.dkgf 2>/dev/null | paste -sd, -)
  cat > /etc/default/informath <<CONF
# The flags of RunInformath -server (doc/server.md, RunInformath -help), on one line.
# After a change: sudo systemctl restart informath
#   -timeout     seconds of a request at most
#   -max-jobs    translations at a time (more are refused: "busy")
#   -max-input   the largest request, in characters (nginx: client_max_body_size)
#   -formalisms  agda, lean, rocq or none: see deploy/README.md before enabling them
#   -public-url  the address of the page; requests from other pages are refused
#   -symboltable-menu  the tables of the page's menu (baseconstants.dkgf the default choice)
INFORMATH_FLAGS="-port=$PORT -timeout=15 -max-jobs=2 -max-input=250000 -formalisms=none -public-url=$URL -symboltable-menu=$TABLES"
CONF
  echo "written"
else
  echo "kept as it is (the tables of a new archive: add them to -symboltable-menu there)"
  grep -q -- "-public-url=$URL" /etc/default/informath || echo "warning: -public-url there is not $URL" >&2
fi

step "the service: informath"
install -m 644 "$SRC/deploy/informath.service" /etc/systemd/system/informath.service
systemctl daemon-reload
systemctl enable informath
systemctl restart informath
# the grammar takes some seconds to read
for i in $(seq 1 60); do
  curl -s -o /dev/null -H "Host: $DOMAIN" "http://127.0.0.1:$PORT/info" && break
  sleep 1
done
curl -sf -o /dev/null -H "Host: $DOMAIN" "http://127.0.0.1:$PORT/info" ||
  fail "the service does not answer: see journalctl -u informath -n 50"
echo "running"

step "nginx"
sed -e "s/DOMAIN/$DOMAIN/g" -e "s/PORT/$PORT/g" "$SRC/deploy/nginx.conf" > /etc/nginx/sites-available/informath
ln -sf /etc/nginx/sites-available/informath /etc/nginx/sites-enabled/informath
nginx -t
systemctl reload nginx

if [ "$TLS" = yes ]; then
  step "HTTPS: certbot"
  # (the site file was written again above: an existing certificate is put in it again;
  # certbot's timer renews it)
  if [ -d "/etc/letsencrypt/live/$DOMAIN" ]; then
    certbot install --nginx --cert-name "$DOMAIN" --non-interactive --redirect
  else
    certbot --nginx -d "$DOMAIN" --non-interactive --agree-tos -m "$EMAIL" --redirect
  fi
  systemctl reload nginx
fi

if [ "$FIREWALL" = yes ]; then
  step "firewall: ufw"
  # ssh first, at the ports that sshd listens to, so that this session is not cut
  SSH_PORTS=$( (ss -tlnpH 2>/dev/null | grep '"sshd"' | awk '{print $4}' | sed 's/.*://'; echo 22) | sort -u)
  for p in $SSH_PORTS; do ufw allow "$p/tcp" >/dev/null; done
  ufw allow 'Nginx Full' >/dev/null
  ufw --force enable
  ufw status
fi

step "check"
CODE=$(curl -s -o /dev/null -w '%{http_code}' "$URL/run" --data-urlencode format=dk \
         --data-urlencode 'input=p : Proof (even 0).' -H "Origin: $URL" || true)
echo "a translation through nginx: HTTP $CODE (200 is right)"
echo
echo "The page: $URL/   (version $(cat "$PREFIX/app/VERSION" 2>/dev/null || echo unknown))"
echo "Its flags: /etc/default/informath; its log: journalctl -u informath -f"
