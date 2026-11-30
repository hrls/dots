#!/usr/bin/env bash
# shellcheck disable=SC2016,SC2029  # askpass body is meant literal; remote paths expand client-side on purpose
# deploy.sh -- drive the install from this machine. Reads .env (GENTOO_HOST, GENTOO_USER, GENTOO_PASS).
#
#   ./deploy.sh preflight   push wx/ to the LiveCD, run preflight.sh there, copy preflight.env back
#   ./deploy.sh bootstrap   push again and run bootstrap.sh inside a tmux session "gentoo"
#                           (the install survives a dropped SSH connection)
#   ./deploy.sh unattended  same, but detached and without the confirmation prompt (YES=1)
#   ./deploy.sh attach      re-attach to that tmux session
#   ./deploy.sh log         follow bootstrap.log
#   ./deploy.sh fetch-log   copy bootstrap.log next to this script
#   ./deploy.sh shell       root shell on the LiveCD
#
# Optional env: ROOT_PASS / USER_PASS (default: GENTOO_PASS), PUBKEY (default ~/.ssh/id_ed25519.pub).
# Password auth needs no sshpass: OpenSSH >= 8.4 honours SSH_ASKPASS_REQUIRE=force.

set -euo pipefail
cd "$(dirname "$0")" || exit 1
[ -f .env ] || { echo "missing .env (GENTOO_HOST=... GENTOO_USER=root GENTOO_PASS=...)"; exit 1; }
set -a
# shellcheck disable=SC1091
. ./.env
set +a
: "${GENTOO_HOST:?}" "${GENTOO_PASS:?}" "${GENTOO_USER:=root}" "${REMOTE_DIR:=/root/wx}"
PUBKEY=${PUBKEY:-$HOME/.ssh/id_ed25519.pub}
T="$GENTOO_USER@$GENTOO_HOST"

ASKPASS=$(mktemp)
trap 'rm -f "$ASKPASS"' EXIT
printf '#!/bin/sh\nprintf %%s "$GENTOO_PASS"\n' >"$ASKPASS"
chmod 700 "$ASKPASS"
export SSH_ASKPASS=$ASKPASS SSH_ASKPASS_REQUIRE=force GENTOO_PASS
# a LiveCD gets a fresh host key every boot, so don't pin it
OPTS=(-o StrictHostKeyChecking=no -o UserKnownHostsFile=/dev/null -o LogLevel=ERROR)

push() {
  ssh "${OPTS[@]}" "$T" "mkdir -p '$REMOTE_DIR' && chmod 700 '$REMOTE_DIR'"
  scp "${OPTS[@]}" -q config.env preflight.sh bootstrap.sh "$T:$REMOTE_DIR/"
  local s
  s=$(mktemp)
  {
    printf 'ROOT_PASS=%q\n' "${ROOT_PASS:-$GENTOO_PASS}"
    printf 'USER_PASS=%q\n' "${USER_PASS:-$GENTOO_PASS}"
    if [ -r "$PUBKEY" ]; then printf 'AUTHORIZED_KEY=%q\n' "$(cat "$PUBKEY")"; fi
  } >"$s"
  scp "${OPTS[@]}" -q "$s" "$T:$REMOTE_DIR/secrets.env"
  rm -f "$s"
  ssh "${OPTS[@]}" "$T" "chmod 600 '$REMOTE_DIR/secrets.env'"
}

case ${1:-preflight} in
  preflight)
    push
    ssh "${OPTS[@]}" -t "$T" "cd '$REMOTE_DIR' && bash preflight.sh" || echo "preflight reported failures -- fix them before bootstrap"
    scp "${OPTS[@]}" -q "$T:$REMOTE_DIR/preflight.env" ./preflight.env && echo "copied back: $PWD/preflight.env"
    ;;
  bootstrap)
    push
    ssh "${OPTS[@]}" -t "$T" "cd '$REMOTE_DIR' && tmux new-session -A -s gentoo 'bash bootstrap.sh 2>&1 | tee -a bootstrap.log; exec bash'"
    ;;
  unattended)
    push
    ssh "${OPTS[@]}" "$T" "cd '$REMOTE_DIR' && tmux new-session -d -s gentoo 'YES=1 bash bootstrap.sh 2>&1 | tee -a bootstrap.log'"
    echo "started tmux session 'gentoo' on $GENTOO_HOST -- follow with: $0 log"
    ;;
  attach) ssh "${OPTS[@]}" -t "$T" "tmux attach -t gentoo" ;;
  log) ssh "${OPTS[@]}" "$T" "tail -n 60 -f '$REMOTE_DIR/bootstrap.log'" ;;
  fetch-log) scp "${OPTS[@]}" -q "$T:$REMOTE_DIR/bootstrap.log" ./bootstrap.log && echo "saved $PWD/bootstrap.log" ;;
  shell) ssh "${OPTS[@]}" -t "$T" ;;
  *) sed -n '3,14p' "$0"; exit 2 ;;
esac
