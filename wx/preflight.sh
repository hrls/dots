#!/usr/bin/env bash
# preflight.sh -- run on the Gentoo LiveCD *before* bootstrap.sh.
#
# Checks only the availability of the public sources the AMD64 handbook installation pulls from:
# HTTPS distfile mirrors, the signed stage3 pointer / tarball / checksums, the portage snapshot,
# rsync:// and git sync endpoints, NTP, keyservers, the binhost. Signatures are verified against
# the release keys shipped on the LiveCD, whose fingerprints are compared with gentoo.org.
# Where the handbook allows an alternative (another mirror instead of distfiles.gentoo.org,
# webrsync instead of rsync://, an HTTPS Date header instead of NTP) it picks one and records the
# decision in preflight.env, which bootstrap.sh sources.
#
# Nothing about the local machine (disk, firmware, tools) is inspected here -- bootstrap.sh does that.
# Exit 0 = every required source reachable, 1 = at least one FAIL.

set -uo pipefail
cd "$(dirname "$(readlink -f "$0")")" || exit 1
# shellcheck source=config.env
[ -f ./config.env ] && . ./config.env
: "${STAGE3_FLAVOR:=hardened-openrc}" "${GETBINPKG:=0}" "${WEBRSYNC_NO_KEY_REFRESH:=0}" "${SYNC_KEY_REFRESH:=yes}"

OUT=preflight.env
ARCH=amd64
POINTER="releases/$ARCH/autobuilds/latest-stage3-$ARCH-$STAGE3_FLAVOR.txt"
KEYFILE=/usr/share/openpgp-keys/gentoo-release.asc

# Official fingerprints: https://www.gentoo.org/downloads/signatures/
FPR_RELEASE_AUTO=13EBBDBEDE7A12775DFDB1BABB572E0E2D182910  # Automated Weekly Release Key: stage3 tarballs + latest-*.txt
FPR_RELEASE_ENG=D99EAC7379A850BCE47DA5F29E6438C817072058   # Release Engineering: install media
FPR_SNAPSHOT=DCD05B71EAB94199527F44ACDB6B8C1F96D8BF6D      # Portage snapshot signing: emerge-webrsync
FPR_GIT_MIRROR=EF9538C9E8E64311A52CDEDFA13D0EF1914E7A72    # repository mirrors git signing: git sync

# Official HTTPS distfile mirrors (https://api.gentoo.org/mirrors/distfiles.xml), in order of preference.
# Override: MIRRORS="https://a https://b" bash preflight.sh
MIRRORS=${MIRRORS:-"
https://distfiles.gentoo.org
https://mirror.yandex.ru/gentoo-distfiles
https://mirror.ps.kz/gentoo/pub
https://ftp.linux.org.tr/gentoo
https://ftp.fau.de/gentoo
https://ftp.gwdg.de/pub/linux/gentoo
https://mirror.init7.net/gentoo
https://mirrors.dotsrc.org/gentoo
https://mirror.leaseweb.com/gentoo
https://gentoo.osuosl.org
https://mirrors.kernel.org/gentoo
https://mirrors.mit.edu/gentoo-distfiles
"}

PASS=0 WARN=0 FAIL=0
ok()   { PASS=$((PASS + 1)); printf '  \e[32mOK  \e[0m %s\n' "$*"; }
warn() { WARN=$((WARN + 1)); printf '  \e[33mWARN\e[0m %s\n' "$*"; }
fail() { FAIL=$((FAIL + 1)); printf '  \e[31mFAIL\e[0m %s\n' "$*"; }
note() { printf '       %s\n' "$*"; }
section() { printf '\n\e[1m== %s\e[0m\n' "$*"; }
http_head() { curl -fsSI --max-time "${2:-15}" -o /dev/null "$1" 2>/dev/null; }
http_time() { curl -fsSL --max-time "${2:-15}" -o /dev/null -w '%{time_total}' "$1" 2>/dev/null; }
probe() { # url description  -> WARN only (nothing the install cannot work around)
  if http_head "$1"; then ok "$2"; else warn "$2 -- unreachable: $1"; fi
}

declare -A DECISION
printf 'preflight: public sources for a %s stage3 install -- %s\n' "$STAGE3_FLAVOR" "$(date -u +%FT%TZ)"

# ---------------------------------------------------------------- signing keys shipped on the medium
section "Gentoo release signing keys (needed to verify everything below)"
GNUPGHOME=$(mktemp -d); export GNUPGHOME
if [ -r "$KEYFILE" ]; then
  gpg --quiet --import "$KEYFILE" 2>/dev/null
  have=$(gpg --with-colons --list-keys 2>/dev/null | awk -F: '$1 == "fpr" {print $10}')
  for pair in "$FPR_RELEASE_AUTO:Automated Weekly Release Key (stage3, latest-*.txt)" \
              "$FPR_RELEASE_ENG:Release Engineering key (install media)" \
              "$FPR_SNAPSHOT:Portage snapshot key (emerge-webrsync)" \
              "$FPR_GIT_MIRROR:repo mirrors git key (git sync)"; do
    fpr=${pair%%:*}; what=${pair#*:}
    if grep -q "^$fpr$" <<<"$have"; then ok "$what  ${fpr:0:8}...${fpr: -8}"; else fail "$what missing from $KEYFILE"; fi
  done
  now=$(date +%s)
  while IFS=: read -r _ _ _ _ kid _ exp _; do
    if [ -n "$exp" ] && [ "$exp" -lt $((now + 30 * 86400)) ]; then warn "key $kid expires $(date -u -d @"$exp" +%F) -- refresh keys if verification fails"; fi
  done < <(gpg --with-colons --list-keys 2>/dev/null | awk -F: '$1 == "pub"')
else
  fail "$KEYFILE missing (sec-keys/openpgp-keys-gentoo-release). Alternatives:"
  note "gpg --keyserver hkps://keys.gentoo.org --recv-keys $FPR_RELEASE_AUTO $FPR_SNAPSHOT"
  note "gpg --auto-key-locate=clear,nodefault,wkd --locate-keys releng@gentoo.org"
  note "curl -O https://qa-reports.gentoo.org/output/service-keys.gpg && gpg --import service-keys.gpg"
fi

# ---------------------------------------------------------------- network basics
section "Network"
if ip -4 route show default | grep -q .; then
  ok "default route via $(ip -4 route show default | awk '{print $3, "dev", $5}' | head -1)"
else
  fail "no IPv4 default route -- bring the link up first (dhcpcd <iface>)"
fi
if getent hosts distfiles.gentoo.org >/dev/null; then
  ok "DNS resolves distfiles.gentoo.org"
else
  fail "DNS broken -- e.g. echo 'nameserver 1.1.1.1' > /etc/resolv.conf"
fi

# ---------------------------------------------------------------- stage3 mirrors over HTTPS
section "Stage3 / distfiles mirrors (HTTPS)"
WORKING=()
for m in $MIRRORS; do
  m=${m%/}
  t=$(http_time "$m/$POINTER")
  if [ -n "$t" ]; then ok "$m (${t}s)"; WORKING+=("$m"); else note "unreachable: $m"; fi
done
PRIMARY=
if [ ${#WORKING[@]} -eq 0 ]; then
  fail "no HTTPS mirror reachable -- pass MIRRORS=... from https://www.gentoo.org/downloads/mirrors/ or export https_proxy=..."
else
  PRIMARY=${WORKING[0]}
  if [ "$PRIMARY" = https://distfiles.gentoo.org ]; then
    ok "primary mirror: distfiles.gentoo.org (handbook default)"
  else
    warn "distfiles.gentoo.org blocked -> GENTOO_MIRRORS primary is $PRIMARY (stage3, snapshots and distfiles all come from it)"
  fi
  DECISION[GENTOO_MIRROR]=$PRIMARY
  DECISION[GENTOO_MIRRORS]="${WORKING[*]:0:3}"
fi

# ---------------------------------------------------------------- clock (needs a mirror for the fallback)
section "Clock"
offset=$(timeout 25 chronyd -Q -t 5 'server pool.ntp.org iburst' 2>&1 | sed -n 's/.*wrong by \([-0-9.]*\) seconds.*/\1/p' | head -1)
if [ -n "$offset" ]; then
  abs=${offset#-}; abs=${abs%.*}; abs=${abs:-0}
  if [ "$abs" -gt 60 ]; then
    warn "system clock is off by ${offset}s from NTP -- bootstrap.sh runs chronyd -q first (TLS and gpg need a sane clock)"
    [ "$abs" -ge 1800 ] && note "an offset of whole hours means the RTC holds local time; bootstrap.sh writes UTC back (hwclock --systohc --utc). Dual-booting Windows? set clock=\"local\" in /etc/conf.d/hwclock instead"
  else
    ok "clock within ${offset}s of NTP (udp/123 reachable)"
  fi
  DECISION[NTP_METHOD]=chrony
else
  if [ -n "$PRIMARY" ] && d=$(curl -sI --max-time 15 "$PRIMARY/" | sed -n 's/^[Dd]ate: *//p' | tr -d '\r' | head -1) && [ -n "$d" ]; then
    warn "NTP (udp/123) blocked -> the clock will be set from the HTTPS Date header of $PRIMARY ($d)"
    DECISION[NTP_METHOD]=http
  else
    fail "neither NTP nor an HTTPS Date header is available; set the clock by hand: date -u MMDDhhmmYYYY"
  fi
fi

# ---------------------------------------------------------------- signatures (online part)
section "Stage3 pointer, tarball and signatures on $PRIMARY"
if [ -n "$PRIMARY" ] && [ -r "$KEYFILE" ]; then
  tmp=$(mktemp -d)
  if curl -fsSL --max-time 30 -o "$tmp/latest.txt" "$PRIMARY/$POINTER" \
     && gpg --status-fd 1 --verify "$tmp/latest.txt" 2>/dev/null | grep -q "VALIDSIG .*$FPR_RELEASE_AUTO"; then
    ok "latest-stage3-$ARCH-$STAGE3_FLAVOR.txt is signed by the Automated Weekly Release Key"
    path=$(awk '/^[0-9]{8}T[0-9]{6}Z\/stage3-/ {print $1}' "$tmp/latest.txt")
    size=$(awk '/^[0-9]{8}T[0-9]{6}Z\/stage3-/ {print $2}' "$tmp/latest.txt")
    if [ -n "$path" ]; then
      ok "current stage3: $(basename "$path") ($((size / 1024 / 1024)) MiB)"
      DECISION[STAGE3_PATH]=$path
      for ext in "" .asc .sha256 .DIGESTS .CONTENTS.gz; do
        url="$PRIMARY/releases/$ARCH/autobuilds/$path$ext"
        if http_head "$url" 30; then
          ok "$(basename "$path$ext")"
        elif [ -z "$ext" ] || [ "$ext" = .asc ]; then
          fail "missing on mirror: $url"
        else
          warn "missing on mirror (optional): $(basename "$url")"
        fi
      done
    else
      fail "cannot parse a stage3 path out of the pointer file"
    fi
  else
    fail "pointer file missing or its signature does not verify against the bundled keys"
    note "alternatives: another mirror (MIRRORS=...), or refresh keys: gpg --keyserver hkps://keys.gentoo.org --recv-keys $FPR_RELEASE_AUTO"
  fi
  rm -rf "$tmp"
fi

# ---------------------------------------------------------------- ebuild repository sync
section "Ebuild repository"
if [ -n "$PRIMARY" ]; then
  if http_head "$PRIMARY/snapshots/gentoo-latest.tar.xz" && http_head "$PRIMARY/snapshots/gentoo-latest.tar.xz.gpgsig"; then
    ok "portage snapshot + .gpgsig available (emerge-webrsync over HTTPS)"
  else
    fail "$PRIMARY has no /snapshots/ -- emerge-webrsync would fail; choose another mirror"
  fi
fi
if timeout 20 rsync --list-only rsync://rsync.gentoo.org/gentoo-portage/ >/dev/null 2>&1; then
  ok "rsync://rsync.gentoo.org (tcp/873) works -> sync-type = rsync (handbook default)"
  DECISION[SYNC_TYPE]=rsync
else
  warn "rsync protocol blocked -> repos.conf gets sync-type = webrsync (HTTPS snapshots; emerge --sync keeps working)"
  DECISION[SYNC_TYPE]=webrsync
fi
probe "https://anongit.gentoo.org/git/repo/sync/gentoo.git/info/refs?service=git-upload-pack" "anongit.gentoo.org (git sync alternative)"
probe "https://github.com/gentoo-mirror/gentoo" "github.com/gentoo-mirror (git sync alternative)"

# ---------------------------------------------------------------- key refresh (gemato: WKD for every key, else keyserver)
section "OpenPGP key refresh used by emerge-webrsync and emerge --sync"
wkd_ok=1
for id in releng@gentoo.org infrastructure@gentoo.org repomirrorci@gentoo.org; do
  if timeout 45 gpg --quiet --batch --auto-key-locate clear,nodefault,wkd --locate-external-keys "$id" >/dev/null 2>&1; then
    ok "WKD $id"
  else
    warn "WKD $id unreachable (https://gentoo.org/.well-known/openpgpkey/)"; wkd_ok=0
  fi
done
if timeout 45 gpg --quiet --batch --keyserver hkps://keys.gentoo.org --recv-keys "$FPR_RELEASE_AUTO" >/dev/null 2>&1; then
  ok "keyserver hkps://keys.gentoo.org"; ks_ok=1
else
  warn "keyserver hkps://keys.gentoo.org unreachable"; ks_ok=0
fi
if [ "$wkd_ok" = 1 ] || [ "$ks_ok" = 1 ]; then
  ok "a refresh path works -> default key verification is fine for emerge-webrsync and emerge --sync"
  [ "$WEBRSYNC_NO_KEY_REFRESH" = 1 ] && note "WEBRSYNC_NO_KEY_REFRESH=1 is set anyway: the initial snapshot will be verified offline"
  [ "$SYNC_KEY_REFRESH" = no ] && note "SYNC_KEY_REFRESH=no is set anyway: emerge --sync will skip the refresh"
else
  if [ "$WEBRSYNC_NO_KEY_REFRESH" = 1 ]; then
    warn "no refresh path; WEBRSYNC_NO_KEY_REFRESH=1 -> the initial snapshot is verified offline against the bundled key"
  else
    fail "no refresh path: the initial emerge-webrsync would fail -> set WEBRSYNC_NO_KEY_REFRESH=1 in config.env"
  fi
  if [ "$SYNC_KEY_REFRESH" = no ]; then
    ok "SYNC_KEY_REFRESH=no -> emerge --sync (rsync/git) skips the refresh; webrsync-offline is installed for webrsync"
  else
    warn "later emerge --sync would retry the keyserver for up to 20 min and fail -> set SYNC_KEY_REFRESH=no in config.env"
  fi
fi

# ---------------------------------------------------------------- everything else the install may touch
section "Other endpoints (informational)"
probe "https://cdn.kernel.org/" "cdn.kernel.org (gentoo-kernel-bin upstream SRC_URI; the mirror carries it too)"
probe "https://api.gentoo.org/mirrors/distfiles.xml" "api.gentoo.org (mirrorselect)"
probe "https://wiki.gentoo.org/" "wiki.gentoo.org (documentation only)"
if [ "$GETBINPKG" = 1 ] && [ -n "$PRIMARY" ]; then
  v3="$PRIMARY/releases/$ARCH/binpackages/23.0/x86-64-v3/Packages"
  v1="$PRIMARY/releases/$ARCH/binpackages/23.0/x86-64/Packages"
  if http_head "$v3" 30 && http_head "$v1" 30; then ok "binhost x86-64-v3 + x86-64 reachable"; else fail "GETBINPKG=1 but the binhost is not reachable on $PRIMARY"; fi
fi

# ---------------------------------------------------------------- summary
section "Summary"
printf '  %d ok, %d warnings, %d failures\n' "$PASS" "$WARN" "$FAIL"
{
  echo "# generated by preflight.sh $(date -u +%FT%TZ) on $(hostname) -- sourced by bootstrap.sh"
  for k in $(printf '%s\n' "${!DECISION[@]}" | sort); do printf '%s=%q\n' "$k" "${DECISION[$k]}"; done
  printf 'PREFLIGHT_OK=%d\n' "$([ "$FAIL" -eq 0 ] && echo 1 || echo 0)"
} >"$OUT"
echo "  decisions written to $PWD/$OUT:"
sed 's/^/    /' "$OUT"
rm -rf "$GNUPGHOME"
[ "$FAIL" -eq 0 ]
