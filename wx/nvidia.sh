#!/usr/bin/env bash
# nvidia.sh -- NVIDIA driver on the installed workstation (Gentoo, distribution kernel, OpenRC). Run as root.
# Follows https://wiki.gentoo.org/wiki/NVIDIA/nvidia-drivers as of 2026-09.
#
#   nvidia.sh check     requirements report, read-only; exit 1 on any FAIL
#   nvidia.sh install   check, then: package.use, fetch, emerge x11-drivers/nvidia-drivers, initramfs check,
#                       live switch nouveau -> nvidia, nvidia-smi verification
#
# Every run is logged to /var/log/wx/nvidia-<timestamp>.log (world-readable) -- that log is the protocol.
#
# Knobs (environment):
#   NVIDIA_USE="X wayland -tools"   USE flags for x11-drivers/nvidia-drivers. tools = nvidia-settings GUI, pulls the
#                                   whole GTK3 stack -- enable once a desktop exists. abi_x86_32 for Steam/Wine.
#   PERSISTENCED=0                  1 = USE=persistenced + enable the nvidia-persistenced service (headless/compute)
#   FORCE=0                         1 = install even if check reports FAIL

set -euo pipefail
: "${NVIDIA_USE:=X wayland -tools}" "${PERSISTENCED:=0}" "${FORCE:=0}"
LOGDIR=/var/log/wx
mkdir -p "$LOGDIR"
LOG="$LOGDIR/nvidia-$(date +%Y%m%d-%H%M%S).log"
exec > >(tee -a "$LOG") 2>&1

PASS=0 WARN=0 FAIL=0
ok()   { PASS=$((PASS + 1)); printf '  \e[32mOK  \e[0m %s\n' "$*"; }
warn() { WARN=$((WARN + 1)); printf '  \e[33mWARN\e[0m %s\n' "$*"; }
fail() { FAIL=$((FAIL + 1)); printf '  \e[31mFAIL\e[0m %s\n' "$*"; }
note() { printf '       %s\n' "$*"; }
log()  { printf '\n\e[1;34m==> %s\e[0m %s\n' "$(date +%H:%M:%S)" "$*"; }
die()  { printf '\e[1;31m!! %s\e[0m\n' "$*" >&2; exit 1; }
trap 'printf "\e[1;31m!! failed at line %s: %s\e[0m\n" "$LINENO" "$BASH_COMMAND" >&2' ERR
section() { printf '\n\e[1m== %s\e[0m\n' "$*"; }

[ "$(id -u)" = 0 ] || die "run as root"
printf 'nvidia.sh %s -- %s on %s, log %s\n' "${1:-check}" "$(date -u +%FT%TZ)" "$(hostname)" "$LOG"

kcfg() { # kcfg CONFIG_NAME -> y|m|n|unknown  (running kernel's config)
  local f v
  f="/boot/config-$(uname -r)"
  [ -r "$f" ] || f=/usr/src/linux/.config
  v=$(grep -E "^CONFIG_$1=" "$f" 2>/dev/null | cut -d= -f2)
  case $v in y | m) echo "$v" ;; "") grep -qE "^# CONFIG_$1 is not set" "$f" 2>/dev/null && echo n || echo unknown ;; *) echo "$v" ;; esac
}

USEFILE=/etc/portage/package.use/nvidia
use_line() { printf 'x11-drivers/nvidia-drivers %s\n' "$NVIDIA_USE$([ "$PERSISTENCED" = 1 ] && echo ' persistenced')"; }

resolve_use() { # append the USE changes portage asks for (only USE changes; masks/keywords are never touched)
  local out
  for _ in 1 2 3; do
    if out=$(emerge -pq x11-drivers/nvidia-drivers 2>&1); then return 0; fi
    if grep -q 'USE changes are necessary' <<<"$out" && ! grep -qE 'keyword changes|mask changes' <<<"$out"; then
      grep -E '^[<>=~]*[a-z0-9-]+/[A-Za-z0-9._+-]+ [A-Za-z0-9_ +-]+$' <<<"$out" | while IFS= read -r line; do
        grep -qxF "$line" "$USEFILE" || { echo "$line" >>"$USEFILE"; note "added USE change from portage: $line"; }
      done
    else
      printf '%s\n' "$out"
      die "portage cannot resolve x11-drivers/nvidia-drivers (a mask or keyword change would be needed)"
    fi
  done
  die "USE changes still unresolved after 3 rounds"
}

check() {
  local gpus slot drv kver src
  set +e # every check must run

  section "GPU"
  gpus=$(lspci -d 10de: -nn | grep -E '\[03(00|02|80)\]' || true)
  if [ -n "$gpus" ]; then
    while IFS= read -r g; do
      slot=${g%% *}
      drv=$(basename "$(readlink "/sys/bus/pci/devices/0000:$slot/driver" 2>/dev/null)" 2>/dev/null || echo none)
      ok "$g"
      note "currently bound to: ${drv:-none}"
    done <<<"$gpus"
    if grep -qE '\[10de:2c[0-9a-f]{2}\]|Blackwell|GB2' <<<"$gpus"; then note "Blackwell: needs >=nvidia-drivers-595 (open kernel module, always on since 595)"; fi
  else
    fail "no NVIDIA display device on the PCI bus (lspci -d 10de:)"
  fi

  section "Kernel"
  kver=$(uname -r)
  src=$(readlink /usr/src/linux 2>/dev/null || true)
  if [ "$src" = "linux-$kver" ]; then ok "running $kver, /usr/src/linux -> $src"; else warn "running $kver but /usr/src/linux -> ${src:-unset}; the module builds for the dist-kernel version, reboot into it afterwards"; fi
  if portageq envvar USE 2>/dev/null | grep -qw dist-kernel; then ok "USE=dist-kernel is global (driver rebuilds automatically on kernel updates)"; else warn "USE=dist-kernel not global; add it to make.conf or run emerge @module-rebuild after kernel updates"; fi
  for pair in "DRM_TTM_HELPER:ym:required" "DRM_FBDEV_EMULATION:y:required" "DRM_KMS_HELPER:ym:recommended" "SYSVIPC:y:recommended" "MTRR:y:recommended"; do
    IFS=: read -r opt want kind <<<"$pair"
    v=$(kcfg "$opt")
    if [[ $want == *$v* ]] && [ "$v" != unknown ]; then ok "CONFIG_$opt=$v"; elif [ "$kind" = required ]; then fail "CONFIG_$opt=$v (ebuild requires it)"; else warn "CONFIG_$opt=$v ($kind)"; fi
  done
  for opt in LOCKDEP SLUB_DEBUG_ON DEBUG_MUTEXES MODULE_SIG_FORCE; do
    v=$(kcfg "$opt"); if [ "$v" = y ]; then warn "CONFIG_$opt=y (should be off for nvidia-drivers)"; else ok "CONFIG_$opt off"; fi
  done
  [ "$(kcfg DRM_NOUVEAU)" = m ] && note "CONFIG_DRM_NOUVEAU=m: the ebuild installs a blacklist; nouveau is unloaded live at install time"
  [ "$(kcfg X86_KERNEL_IBT)" = y ] && note "CONFIG_X86_KERNEL_IBT=y: Intel-only feature, inactive on this AMD CPU; the open module supports it anyway"
  sb=/sys/firmware/efi/efivars/SecureBoot-8be4df61-93ca-11d2-aa0d-00e098032b8c
  if [ -r "$sb" ] && [ "$(od -An -tu1 "$sb" | awk '{print $NF}')" = 1 ]; then fail "Secure Boot enabled: unsigned nvidia modules will not load (USE=modules-sign + enrol a key, or disable)"; else ok "Secure Boot disabled, module signature enforcement: $(cat /sys/module/module/parameters/sig_enforce 2>/dev/null || echo ?)"; fi

  section "Portage"
  if grep -rhsE 'VIDEO_CARDS' /etc/portage/make.conf /etc/portage/package.use | grep -qw nvidia; then ok "VIDEO_CARDS includes nvidia: $(grep -rhsE 'VIDEO_CARDS' /etc/portage/make.conf /etc/portage/package.use | tr '\n' ' ')"; else fail "VIDEO_CARDS lacks nvidia (echo '*/* VIDEO_CARDS: -* amdgpu radeonsi nvidia' > /etc/portage/package.use/00video_cards)"; fi
  plan=$(emerge -pq --nodeps x11-drivers/nvidia-drivers 2>&1)
  ver=$(grep -oE 'nvidia-drivers-[0-9]+(\.[0-9]+)*' <<<"$plan" | head -1 | sed 's/nvidia-drivers-//')
  if [ -n "$ver" ] && ! grep -qiE 'masked|license' <<<"$plan"; then
    ok "portage resolves x11-drivers/nvidia-drivers-$ver (license and keywords accepted)"
    if [ "${ver%%.*}" -ge 595 ]; then ok "version >= 595: open kernel module, Blackwell supported"; else warn "version < 595: check Blackwell support / kernel-open"; fi
  else
    fail "nvidia-drivers is masked or its license is not accepted:"; printf '%s\n' "$plan" | sed 's/^/       /' | head -12
  fi
  # full plan with the intended flags: a transient package.use entry (removed right after) instead of USE= in the
  # environment, which would apply the flags to every package and hide dependency USE requirements
  local tmpuse=/etc/portage/package.use/zz-wx-nvidia-check fullout
  [ -e "$USEFILE" ] || { use_line >"$tmpuse"; }
  fullout=$(emerge -pq x11-drivers/nvidia-drivers 2>&1 || true)
  rm -f "$tmpuse"
  full=$(grep -c '^\[ebuild' <<<"$fullout" || true)
  note "full dependency plan with USE=\"$NVIDIA_USE\": $full packages (tools/GTK stack excluded: $(grep -q -- '-tools' <<<"$NVIDIA_USE" && echo yes || echo no))"
  if grep -q 'USE changes are necessary' <<<"$fullout"; then
    warn "dependencies need USE changes; install applies them to $USEFILE automatically:"
    grep -E '^[<>=~]*[a-z0-9-]+/[A-Za-z0-9._+-]+ [A-Za-z0-9_ +-]+$' <<<"$fullout" | sed 's/^/       /'
  elif grep -qE 'keyword changes|mask changes' <<<"$fullout"; then
    fail "dependencies need keyword/mask changes (not automated):"; grep -E '^(#|[<>=~])' <<<"$fullout" | sed 's/^/       /' | head -12
  else
    ok "dependency USE flags consistent, nothing to unmask"
  fi
  free=$(df -BG --output=avail /var/tmp | tail -1 | tr -dc 0-9)
  if [ "${free:-0}" -ge 5 ]; then ok "${free}G free under /var/tmp"; else fail "only ${free}G free under /var/tmp"; fi

  section "Sources (hosts portage would fetch from)"
  hosts=$(emerge -pf --nodeps x11-drivers/nvidia-drivers 2>/dev/null | grep -oE 'https?://[^/ ]+' | sort -u)
  for h in $hosts; do
    code=$(curl -sS -o /dev/null -w '%{http_code}' --max-time 15 -I "$h/" 2>/dev/null || true)
    if [ -n "$code" ] && [ "$code" != 000 ]; then ok "$h (HTTP $code)"; else warn "$h unreachable -- install runs emerge --fetchonly first, so a blocked host fails early"; fi
  done

  section "Current driver state"
  if lsmod | grep -q '^nouveau'; then
    rc=$(cat /sys/module/nouveau/refcnt 2>/dev/null || echo ?)
    if [ "$rc" = 0 ]; then ok "nouveau loaded, refcount 0 -> can be unloaded live"; else warn "nouveau in use (refcount $rc) -> a reboot is needed after install"; fi
  else
    ok "nouveau not loaded"
  fi
  if lsmod | grep -q '^nvidia'; then note "nvidia modules already loaded: $(lsmod | awk '/^nvidia/ {print $1}' | tr '\n' ' ')"; fi
  if compgen -G "/var/db/pkg/x11-drivers/nvidia-drivers-*" >/dev/null; then note "installed: $(basename -a /var/db/pkg/x11-drivers/nvidia-drivers-* | tr "\n" " ")"; fi

  section "Summary"
  printf '  %d ok, %d warnings, %d failures\n' "$PASS" "$WARN" "$FAIL"
  set -e
  [ "$FAIL" -eq 0 ]
}

install() {
  check || { [ "$FORCE" = 1 ] || die "check failed (FORCE=1 to override)"; }
  log "package.use: $(use_line)"
  mkdir -p /etc/portage/package.use
  { printf '# written by wx/nvidia.sh %s\n' "$(date -u +%F)"; use_line; } >"$USEFILE"
  resolve_use
  sed 's/^/       /' "$USEFILE"

  log "fetch (fails early on blocked hosts)"
  emerge --quiet --fetchonly x11-drivers/nvidia-drivers

  log "emerge x11-drivers/nvidia-drivers"
  emerge --verbose --quiet-build=y x11-drivers/nvidia-drivers

  log "installed files of interest"
  ls -1 /etc/modprobe.d/nvidia*.conf /usr/lib/dracut/dracut.conf.d/10-nvidia-drivers.conf 2>/dev/null || true
  grep -hE '^(blacklist|options|alias)' /etc/modprobe.d/nvidia.conf 2>/dev/null | sed 's/^/       /' || true
  find "/lib/modules/$(uname -r)/video" -maxdepth 1 -name '*.ko*' -printf '       %f\n' 2>/dev/null || true

  log "initramfs (dist-kernel rebuilds it; verifying the nouveau blacklist and nvidia modules are inside)"
  local img
  img="/boot/initramfs-$(uname -r).img"
  if lsinitrd "$img" 2>/dev/null | grep -qE 'nvidia\.conf'; then
    ok "$img contains nvidia.conf (nouveau blacklist + module options)"
  else
    warn "$img lacks nvidia.conf -> regenerating via emerge --config sys-kernel/gentoo-kernel-bin"
    emerge --config sys-kernel/gentoo-kernel-bin
    lsinitrd "$img" | grep -E 'nvidia\.conf' || warn "still missing; nouveau may grab the GPU at boot until the initramfs is rebuilt"
  fi

  log "live switch nouveau -> nvidia"
  if lsmod | grep -q '^nouveau'; then
    if modprobe -r nouveau; then ok "nouveau unloaded"; else warn "nouveau busy, reboot to switch"; fi
  fi
  if modprobe nvidia_drm && modprobe nvidia_uvm; then ok "nvidia nvidia_modeset nvidia_drm nvidia_uvm loaded"; else warn "modprobe failed -- see dmesg below"; fi

  if [ "$PERSISTENCED" = 1 ]; then
    log "nvidia-persistenced service"
    rc-update add nvidia-persistenced default || true
    rc-service nvidia-persistenced start || true
  fi

  log "verification"
  nvidia-smi || warn "nvidia-smi failed (see dmesg)"
  printf 'modeset=%s fbdev=%s\n' "$(cat /sys/module/nvidia_drm/parameters/modeset 2>/dev/null || echo ?)" "$(cat /sys/module/nvidia_drm/parameters/fbdev 2>/dev/null || echo ?)"
  ls -l /dev/nvidia* 2>/dev/null || true
  for d in /sys/bus/pci/devices/0000:*; do case $(cat "$d/vendor") in 0x10de) printf '%s -> %s\n' "$(basename "$d")" "$(basename "$(readlink "$d/driver")" 2>/dev/null || echo none)" ;; esac; done
  dmesg | grep -iE 'nvidia|NVRM|nouveau' | tail -15 || true
  modinfo nvidia 2>/dev/null | grep -E '^version|^filename'

  log "done -- log: $LOG"
  echo "    a reboot confirms the blacklist + initramfs path; nvidia-settings later: USE=tools (GTK3), 32-bit: abi_x86_32"
}

case ${1:-check} in
  check) check ;;
  install) install ;;
  *) sed -n '2,17p' "$0"; exit 2 ;;
esac
