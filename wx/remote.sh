#!/usr/bin/env bash
# shellcheck disable=SC2029  # remote paths expand client-side on purpose
# remote.sh -- run a wx/ script on the INSTALLED workstation (deploy.sh is for the LiveCD).
#
#   ./remote.sh run <script> [args]   copy the script to ~/wx on the box and run it as root (foreground)
#   ./remote.sh bg  <script> [args]   same, detached in a root tmux session named after the script
#   ./remote.sh tail                  follow the newest /var/log/wx/*.log
#   ./remote.sh logs                  copy /var/log/wx/*.log into wx/logs/
#   ./remote.sh shell                 shell on the box
#
# .env: WX_HOST (address of the installed system), WX_USER (key-based login), WX_PASS (sudo; default GENTOO_PASS)

set -euo pipefail
cd "$(dirname "$0")" || exit 1
set -a
# shellcheck disable=SC1091
. ./.env
set +a
: "${WX_HOST:?set WX_HOST in .env}" "${WX_USER:=hrls}" "${WX_PASS:=${GENTOO_PASS:?}}"
T="$WX_USER@$WX_HOST"
OPTS=(-o BatchMode=yes -o StrictHostKeyChecking=accept-new -o LogLevel=ERROR)

push() { ssh "${OPTS[@]}" "$T" "mkdir -p ~/wx"; scp "${OPTS[@]}" -q "$1" "$T:~/wx/"; }
# sudo reads the password from stdin (-S), nothing secret lands on a command line
asroot() { printf '%s\n' "$WX_PASS" | ssh "${OPTS[@]}" "$T" "sudo -S -p '' $*"; }

case ${1:-} in
  run) [ -n "${2:-}" ] || { echo "usage: $0 run <script> [args]"; exit 2; }; push "$2"; asroot "bash ~/wx/$(basename "$2") ${*:3}" ;;
  bg)  [ -n "${2:-}" ] || { echo "usage: $0 bg <script> [args]"; exit 2; }; push "$2"; s=$(basename "$2" .sh)
       asroot "tmux new-session -d -s '$s' 'bash ~$WX_USER/wx/$(basename "$2") ${*:3}'" && echo "started root tmux session '$s' on $WX_HOST -- follow with: $0 tail" ;;
  tail) ssh "${OPTS[@]}" "$T" 'f=$(ls -t /var/log/wx/*.log 2>/dev/null | head -1); [ -n "$f" ] && tail -n 40 -F "$f" || echo "no logs yet"' ;;
  logs) mkdir -p logs; scp "${OPTS[@]}" -q "$T:/var/log/wx/*.log" logs/ && ls -1 logs/ ;;
  shell) ssh "${OPTS[@]}" -t "$T" ;;
  *) sed -n '3,11p' "$0"; exit 2 ;;
esac
