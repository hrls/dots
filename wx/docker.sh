#!/usr/bin/env bash
# shellcheck disable=SC2086  # $PKGS / $REGISTRY_MIRRORS are word lists on purpose
# docker.sh -- Docker Engine (+ CLI, buildx, compose, NVIDIA container toolkit) on the installed workstation.
# Gentoo, distribution kernel, OpenRC. Run as root. Follows https://wiki.gentoo.org/wiki/Docker (2026-09).
#
#   docker.sh check     requirements report, read-only; exit 1 on any FAIL
#   docker.sh install   check, then: emerge, daemon.json, service, docker group, NVIDIA runtime, verification
#
# Every run is logged to /var/log/wx/docker-<timestamp>.log -- that log is the protocol.
#
# Knobs (environment):
#   DOCKER_USER=hrls        user added to the docker group (root-equivalent access to the host!). Empty = nobody.
#   NVIDIA_CTK=auto         auto | 1 | 0  -- install app-containers/nvidia-container-toolkit and register the
#                           nvidia runtime when an NVIDIA GPU with the nvidia driver is present
#   REGISTRY_MIRRORS=""     space-separated https URLs written to daemon.json "registry-mirrors" (Docker Hub blocked?)
#   GPU_TEST=1              1 = run `docker run --rm --gpus all ubuntu:24.04 nvidia-smi` at the end (pulls ~30 MB)
#   FORCE=0                 1 = install even if check reports FAIL

set -euo pipefail
: "${DOCKER_USER:=hrls}" "${NVIDIA_CTK:=auto}" "${REGISTRY_MIRRORS:=}" "${GPU_TEST:=1}" "${FORCE:=0}"
LOGDIR=/var/log/wx
mkdir -p "$LOGDIR"
LOG="$LOGDIR/docker-$(date +%Y%m%d-%H%M%S).log"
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
printf 'docker.sh %s -- %s on %s, log %s\n' "${1:-check}" "$(date -u +%FT%TZ)" "$(hostname)" "$LOG"

PKGS="app-containers/docker app-containers/docker-cli app-containers/docker-buildx app-containers/docker-compose"
want_ctk() { # NVIDIA_CTK resolution: auto -> nvidia driver bound to an NVIDIA GPU
  case $NVIDIA_CTK in 1) return 0 ;; 0) return 1 ;; esac
  [ -e /dev/nvidiactl ] && lsmod | grep -q '^nvidia '
}
if want_ctk; then PKGS="$PKGS app-containers/nvidia-container-toolkit"; fi

kcfg() { local f v; f="/boot/config-$(uname -r)"; [ -r "$f" ] || f=/proc/config.gz
  if [[ $f == *.gz ]]; then v=$(zcat "$f" | grep -E "^CONFIG_$1=" | cut -d= -f2); else v=$(grep -E "^CONFIG_$1=" "$f" 2>/dev/null | cut -d= -f2); fi
  echo "${v:-n}"; }

check() {
  set +e
  section "Kernel ($(uname -r))"
  # from the wiki's kernel section + moby's check-config.sh "Generally Necessary" list
  local missing=() opt
  for opt in NAMESPACES NET_NS PID_NS IPC_NS UTS_NS CGROUPS CGROUP_CPUACCT CGROUP_DEVICE CGROUP_FREEZER CGROUP_SCHED CPUSETS MEMCG KEYS VETH BRIDGE BRIDGE_NETFILTER IP_NF_FILTER IP_NF_TARGET_MASQUERADE NETFILTER_XT_MATCH_ADDRTYPE NETFILTER_XT_MATCH_CONNTRACK NETFILTER_XT_MATCH_IPVS NETFILTER_XT_MARK IP_NF_NAT NF_NAT POSIX_MQUEUE OVERLAY_FS; do
    [[ $(kcfg "$opt") == [ym] ]] || missing+=("$opt")
  done
  if [ ${#missing[@]} -eq 0 ]; then ok "all 'generally necessary' options present (namespaces, cgroups, netfilter, veth/bridge, overlayfs)"; else fail "missing kernel options: ${missing[*]}"; fi
  missing=()
  for opt in USER_NS SECCOMP SECCOMP_FILTER CGROUP_PIDS BLK_CGROUP BLK_DEV_THROTTLING CGROUP_PERF CGROUP_HUGETLB NET_CLS_CGROUP CGROUP_NET_PRIO CFS_BANDWIDTH FAIR_GROUP_SCHED IP_VS VXLAN BRIDGE_VLAN_FILTERING IPVLAN MACVLAN DUMMY BPF_SYSCALL CGROUP_BPF NF_TABLES; do
    [[ $(kcfg "$opt") == [ym] ]] || missing+=("$opt")
  done
  if [ ${#missing[@]} -eq 0 ]; then ok "optional options present (user namespaces, seccomp, pids/io cgroups, ipvs, vxlan, macvlan, bpf, nftables)"; else warn "optional options missing: ${missing[*]}"; fi
  note "authoritative list after install: /usr/share/docker/contrib/check-config.sh"
  if mount | grep -q '^cgroup2 on /sys/fs/cgroup type cgroup2'; then ok "cgroup v2 unified hierarchy mounted (controllers: $(cat /sys/fs/cgroup/cgroup.controllers))"; else warn "no unified cgroup2 at /sys/fs/cgroup -> set rc_cgroup_mode=\"unified\" in /etc/rc.conf, rc-service cgroups restart"; fi

  section "Storage"
  local ft fstype mnt
  mnt=$(findmnt -no TARGET -T /var/lib); fstype=$(findmnt -no FSTYPE -T /var/lib)
  ft=$(xfs_info "$mnt" 2>/dev/null | grep -o 'ftype=[01]' || true) # xfs_info wants the mountpoint
  case $fstype in
    xfs) if [ "$ft" = ftype=1 ]; then ok "/var/lib/docker will live on xfs with $ft (overlay2 supported)"; else fail "xfs without ftype=1: overlay2 unsupported"; fi ;;
    ext4 | btrfs) ok "/var/lib on $fstype (overlay2 supported)" ;;
    *) warn "/var/lib on ${fstype:-unknown}: check overlay2 support" ;;
  esac
  local free; free=$(df -BG --output=avail /var/lib | tail -1 | tr -dc 0-9)
  if [ "${free:-0}" -ge 20 ]; then ok "${free}G free for images and build (/var/lib, /var/tmp)"; else warn "only ${free}G free under /var/lib"; fi

  section "Portage"
  local plan
  plan=$(emerge -pq $PKGS 2>&1)
  if grep -qE 'masked|USE changes are necessary|keyword changes|mask changes' <<<"$plan"; then
    fail "portage cannot resolve: $PKGS"; grep -E '^(#|[<>=~]|!!!)' <<<"$plan" | sed 's/^/       /' | head -15
  else
    ok "$(grep -c '^\[ebuild' <<<"$plan") packages to merge for: ${PKGS//app-containers\//}"
    grep -E '^\[ebuild' <<<"$plan" | grep -E 'docker-[0-9]|containerd|runc|compose|buildx|nvidia-container|dev-lang/go-[0-9]' | sed -E 's/ USE=.*//; s/^\[ebuild +N +\] */       /'
  fi
  note "USE on docker: $(emerge -pv --nodeps app-containers/docker 2>/dev/null | grep -oE 'USE="[^"]*"' || echo '?')"
  if want_ctk; then ok "NVIDIA GPU with nvidia driver present -> nvidia-container-toolkit included (NVIDIA_CTK=$NVIDIA_CTK)"; else note "nvidia-container-toolkit not included (NVIDIA_CTK=$NVIDIA_CTK, nvidia driver loaded: $(lsmod | grep -q '^nvidia ' && echo yes || echo no))"; fi

  section "Registries (from this host)"
  local u code
  for u in "https://registry-1.docker.io/v2/|Docker Hub registry" "https://auth.docker.io/token|Docker Hub auth" "https://production.cloudflare.docker.com/|Docker Hub blobs (CDN)" "https://ghcr.io/v2/|GitHub container registry" "https://nvcr.io/v2/|NVIDIA NGC registry"; do
    code=$(curl -sS -o /dev/null -w '%{http_code}' --max-time 15 "${u%%|*}" 2>/dev/null || true)
    if [ -n "$code" ] && [ "$code" != 000 ]; then ok "${u#*|} (HTTP $code, ${u%%|*})"; else warn "${u#*|} unreachable (${u%%|*}) -- consider REGISTRY_MIRRORS (e.g. https://dockerhub.timeweb.cloud https://mirror.gcr.io)"; fi
  done
  [ -n "$REGISTRY_MIRRORS" ] && note "REGISTRY_MIRRORS=$REGISTRY_MIRRORS will be written to daemon.json"

  section "Users / services"
  if [ -n "$DOCKER_USER" ]; then
    if id "$DOCKER_USER" >/dev/null 2>&1; then ok "user $DOCKER_USER exists -> will join group docker (root-equivalent on this host)"; else fail "DOCKER_USER=$DOCKER_USER does not exist"; fi
  else note "DOCKER_USER empty: only root will talk to the daemon"; fi
  if [ -d /var/db/pkg/app-containers ] && compgen -G "/var/db/pkg/app-containers/docker-[0-9]*" >/dev/null; then note "already installed: $(basename -a /var/db/pkg/app-containers/docker-[0-9]* | tr '\n' ' ')"; fi
  if rc-service docker status >/dev/null 2>&1; then note "docker service is running"; fi

  section "Summary"
  printf '  %d ok, %d warnings, %d failures\n' "$PASS" "$WARN" "$FAIL"
  set -e
  [ "$FAIL" -eq 0 ]
}

install() {
  check || { [ "$FORCE" = 1 ] || die "check failed (FORCE=1 to override)"; }

  log "fetch (fails early on blocked hosts)"
  emerge --quiet --fetchonly $PKGS

  log "emerge $PKGS"
  emerge --verbose --quiet-build=y $PKGS

  log "/etc/docker/daemon.json"
  mkdir -p /etc/docker
  if [ -n "$REGISTRY_MIRRORS" ]; then
    printf '{\n  "registry-mirrors": [%s]\n}\n' "$(printf '"%s",' $REGISTRY_MIRRORS | sed 's/,$//')" >/etc/docker/daemon.json
  elif [ ! -s /etc/docker/daemon.json ]; then
    printf '{\n}\n' >/etc/docker/daemon.json
  fi
  if want_ctk; then
    nvidia-ctk runtime configure --runtime=docker # adds "runtimes": {"nvidia": ...} keeping other keys
    ok "nvidia runtime registered in daemon.json"
  fi
  sed 's/^/       /' /etc/docker/daemon.json

  log "service (OpenRC: docker needs containerd, started as a dependency)"
  rc-update add docker default
  if rc-service docker status >/dev/null 2>&1; then rc-service docker restart; else rc-service docker start; fi
  rc-service containerd status | sed 's/^/       containerd: /'
  rc-service docker status | sed 's/^/       docker:     /'

  if [ -n "$DOCKER_USER" ]; then
    log "group docker for $DOCKER_USER (takes effect at next login)"
    usermod -aG docker "$DOCKER_USER"
    id "$DOCKER_USER"
  fi

  log "verification"
  docker version --format 'client {{.Client.Version}} / server {{.Server.Version}} ({{.Server.Os}}/{{.Server.Arch}})'
  docker info --format 'storage {{.Driver}} | cgroup {{.CgroupDriver}} v{{.CgroupVersion}} | runtimes {{range $k, $v := .Runtimes}}{{$k}} {{end}}| default runtime {{.DefaultRuntime}} | data-root {{.DockerRootDir}}' 
  docker info 2>/dev/null | grep -iE 'firewall backend|registry mirrors' -A2 | sed 's/^/       /' || true
  docker compose version; docker buildx version
  log "kernel check per moby (check-config.sh)"
  if [ -x /usr/share/docker/contrib/check-config.sh ]; then
    /usr/share/docker/contrib/check-config.sh 2>&1 | grep -E 'missing|Generally Necessary|Optional Features|Storage Drivers|enabled' | grep -vE 'enabled$' | sed 's/^/       /' || true
    printf '       missing options: %s\n' "$(/usr/share/docker/contrib/check-config.sh 2>&1 | grep -c missing || true)"
  fi
  log "smoke test: hello-world"
  docker run --rm hello-world | sed -n '1,4p'
  if want_ctk && [ "$GPU_TEST" = 1 ]; then
    log "GPU test: nvidia-smi inside a container (--gpus all)"
    docker run --rm --gpus all ubuntu:24.04 nvidia-smi --query-gpu=name,driver_version,memory.total --format=csv
  fi
  log "done -- log: $LOG"
  echo "    $DOCKER_USER must log in again for the docker group (existing shells AND tmux servers keep the old groups:"
  echo "    use 'newgrp docker' or a fresh login + fresh tmux server); rootless mode: see the wiki (dockerd-rootless-setuptool.sh)"
}

case ${1:-check} in
  check) check ;;
  install) install ;;
  *) sed -n '2,18p' "$0"; exit 2 ;;
esac
