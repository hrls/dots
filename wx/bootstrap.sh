#!/usr/bin/env bash
# bootstrap.sh -- Gentoo AMD64 installation (UEFI, GRUB, distribution kernel) following the
# current handbook: https://wiki.gentoo.org/wiki/Handbook:AMD64 . Run as root on the LiveCD
# *after* preflight.sh has passed.
#
#   bash bootstrap.sh            phase 1 (live medium): clock, partition + format DISK, fetch /
#                                verify / unpack stage3, make.conf, then arch-chroot into phase 2
#   bash bootstrap.sh --chroot   phase 2 (inside the chroot, started by phase 1): ebuild repo,
#                                @world, firmware, kernel, fstab, network, services, GRUB, users
#
# Files next to this script:
#   config.env     knobs (disk layout, stage3 flavor, hostname, user, timezone, packages)
#   preflight.env  decisions made by preflight.sh (mirror, sync type, NTP method, stage3 path)
#   secrets.env    ROOT_PASS, USER_PASS, AUTHORIZED_KEY (written by deploy.sh; optional)
# Environment overrides: YES=1 skip the confirmation prompt, REBOOT=1 reboot at the end,
#                        SKIP_PREFLIGHT=1 run without a passing preflight.env.

set -euo pipefail
HERE=$(cd "$(dirname "$(readlink -f "$0")")" && pwd)
MNT=/mnt/gentoo
ARCH=amd64

log() { printf '\n\e[1;34m==> %s\e[0m %s\n' "$(date +%H:%M:%S)" "$*"; }
die() { printf '\e[1;31m!! %s\e[0m\n' "$*" >&2; exit 1; }
trap 'printf "\e[1;31m!! failed at line %s: %s\e[0m\n" "$LINENO" "$BASH_COMMAND" >&2' ERR

# shellcheck disable=SC1090
load() { if [ -f "$1" ]; then . "$1"; fi; }
# shellcheck source=config.env
load "$HERE/config.env"
load "$HERE/preflight.env"
load "$HERE/secrets.env"

: "${DISK:=/dev/nvme0n1}" "${ESP_SIZE:=1G}" "${ROOT_SIZE:=800G}" "${KEEP_HOME:=0}"
: "${STAGE3_FLAVOR:=hardened-openrc}" "${PROFILE:=}"
: "${TARGET_HOSTNAME:=gentoo}" "${TARGET_USER:=}" "${TIMEZONE:=UTC}" "${LOCALE:=en_US.UTF-8}" "${KEYMAP:=us}"
: "${GETBINPKG:=0}" "${GRUB_REMOVABLE:=1}" "${EXTRA_PKGS:=}"
: "${WEBRSYNC_NO_KEY_REFRESH:=0}" "${SYNC_KEY_REFRESH:=yes}"
: "${GENTOO_MIRROR:=https://distfiles.gentoo.org}" "${GENTOO_MIRRORS:=$GENTOO_MIRROR}"
: "${SYNC_TYPE:=rsync}" "${NTP_METHOD:=chrony}" "${XFS_MKFS_OPTS:=auto}" "${STAGE3_PATH:=}" "${PREFLIGHT_OK:=0}"
: "${ROOT_PASS:=}" "${USER_PASS:=$ROOT_PASS}" "${AUTHORIZED_KEY:=}"

INIT=openrc
case $STAGE3_FLAVOR in *systemd*) INIT=systemd ;; esac
part() { case $DISK in *[0-9]) echo "${DISK}p$1" ;; *) echo "${DISK}$1" ;; esac; }
ESP=$(part 1); ROOT=$(part 2); HOME_P=$(part 3)

# ============================================================================ phase 1: live medium
gate() {
  [ "$(id -u)" = 0 ] || die "run as root"
  if [ "${SKIP_PREFLIGHT:-0}" != 1 ] && [ "$PREFLIGHT_OK" != 1 ]; then
    die "no passing preflight.env next to this script -- run preflight.sh first (or SKIP_PREFLIGHT=1)"
  fi
  [ -d /sys/firmware/efi ] || die "not booted in UEFI mode (this script installs GRUB for efi-64)"
  local sb=/sys/firmware/efi/efivars/SecureBoot-8be4df61-93ca-11d2-aa0d-00e098032b8c
  if [ -r "$sb" ] && [ "$(od -An -tu1 "$sb" | awk '{print $NF}')" = 1 ]; then
    die "Secure Boot is enabled -- an unsigned GRUB/kernel will not boot; disable it in firmware setup"
  fi
  if ! grep -q ' /sys/firmware/efi/efivars efivarfs rw' /proc/mounts; then
    mount -o remount,rw efivarfs /sys/firmware/efi/efivars 2>/dev/null || die "efivarfs is not writable; grub-install cannot register the boot entry"
  fi
  for t in sgdisk partprobe wipefs blkid mkfs.vfat mkfs.xfs tar xz gpg sha256sum curl chronyd hwclock; do
    command -v "$t" >/dev/null || die "missing on the live medium: $t"
  done
  [ -b "$DISK" ] || die "$DISK not found"
  if lsblk -no MOUNTPOINTS "$DISK" | grep -q .; then die "$DISK has mounted partitions"; fi
  if [ "$KEEP_HOME" = 1 ] && [ ! -b "$HOME_P" ]; then die "KEEP_HOME=1 but $HOME_P does not exist"; fi
}

confirm() {
  log "plan"
  lsblk -o NAME,SIZE,FSTYPE,PARTTYPENAME,MOUNTPOINTS "$DISK"
  cat <<EOF

  $ESP     $ESP_SIZE    EFI System (vfat)          -> /efi
  $ROOT    $ROOT_SIZE  Linux root x86-64 (xfs)    -> /
  $HOME_P  rest  Linux /home (xfs)          -> /home $([ "$KEEP_HOME" = 1 ] && echo '(kept as is)')
  stage3 $STAGE3_FLAVOR from $GENTOO_MIRROR   sync=$SYNC_TYPE ntp=$NTP_METHOD
  hostname=$TARGET_HOSTNAME user=${TARGET_USER:-none} tz=$TIMEZONE locale=$LOCALE init=$INIT
EOF
  if [ "${YES:-0}" != 1 ]; then
    local ans
    read -rp "This DESTROYS $DISK$([ "$KEEP_HOME" = 1 ] && echo ' except partition 3'). Type '$(basename "$DISK")' to continue: " ans \
      || die "no answer on stdin (not a terminal?) -- run interactively or with YES=1"
    [ "$ans" = "$(basename "$DISK")" ] || die "aborted"
  fi
}

set_clock() {
  log "clock via $NTP_METHOD (handbook: chronyd -q)"
  if [ "$NTP_METHOD" = http ]; then
    local d
    d=$(curl -fsI --max-time 20 "$GENTOO_MIRROR/" | sed -n 's/^[Dd]ate: *//p' | tr -d '\r' | head -1)
    [ -n "$d" ] || die "no Date header from $GENTOO_MIRROR"
    date -u -s "$d"
  else
    if ! timeout 90 chronyd -q; then
      log "chronyd -q failed, falling back to the HTTPS Date header of $GENTOO_MIRROR"
      local d
      d=$(curl -fsI --max-time 20 "$GENTOO_MIRROR/" | sed -n 's/^[Dd]ate: *//p' | tr -d '\r' | head -1)
      [ -n "$d" ] || die "no NTP and no Date header"
      date -u -s "$d"
    fi
  fi
  hwclock --systohc --utc # RTC now holds UTC, matching the default clock="UTC" of the new system
  date -u
}

partition() {
  if [ "$KEEP_HOME" = 1 ]; then
    log "KEEP_HOME=1: keeping the partition table, wiping only $ESP and $ROOT"
    wipefs -a "$ESP" "$ROOT"
  else
    log "partitioning $DISK (GPT: ef00 / 8304 / 8302)"
    sgdisk --zap-all "$DISK"
    sgdisk -n 1:0:+"$ESP_SIZE" -t 1:ef00 -c 1:esp \
           -n 2:0:+"$ROOT_SIZE" -t 2:8304 -c 2:root \
           -n 3:0:0 -t 3:8302 -c 3:home "$DISK"
  fi
  partprobe "$DISK"
  udevadm settle
  sgdisk -p "$DISK"
}

format() {
  log "filesystems"
  if [ "$XFS_MKFS_OPTS" = auto ]; then
    # handbook: mkfs.xfs -c options=/usr/share/xfsprogs/mkfs/lts_6.18.conf (features the 6.18 LTS dist-kernel supports)
    local conf=/usr/share/xfsprogs/mkfs/lts_6.18.conf
    if [ -r "$conf" ]; then XFS_MKFS_OPTS="-c options=$conf"; else XFS_MKFS_OPTS=""; fi
  fi
  mkfs.vfat -F 32 -n ESP "$ESP"
  # shellcheck disable=SC2086
  mkfs.xfs -f $XFS_MKFS_OPTS -L root "$ROOT"
  if [ "$KEEP_HOME" != 1 ]; then
    # shellcheck disable=SC2086
    mkfs.xfs -f $XFS_MKFS_OPTS -L home "$HOME_P"
  fi
}

stage3() {
  log "stage3 $STAGE3_FLAVOR from $GENTOO_MIRROR"
  local base="$GENTOO_MIRROR/releases/$ARCH/autobuilds" pointer="latest-stage3-$ARCH-$STAGE3_FLAVOR.txt" path tb
  GNUPGHOME=$(mktemp -d); export GNUPGHOME
  gpg --quiet --import /usr/share/openpgp-keys/gentoo-release.asc
  mkdir -p "$MNT"
  mount "$ROOT" "$MNT"
  cd "$MNT"
  curl -fsSL -o "$pointer" "$base/$pointer"
  gpg --verify "$pointer"
  path=$(awk '/^[0-9]{8}T[0-9]{6}Z\/stage3-/ {print $1}' "$pointer")
  [ -n "$path" ] || die "cannot parse $pointer"
  if [ -n "$STAGE3_PATH" ] && [ "$STAGE3_PATH" != "$path" ]; then log "note: pointer moved since preflight ($STAGE3_PATH -> $path)"; fi
  tb=$(basename "$path")
  local progress=-sS
  if [ -t 2 ]; then progress=--progress-bar; fi # no progress bars in a piped log
  for ext in "" .asc .sha256; do
    curl -fL "$progress" -o "$tb$ext" "$base/$path$ext"
  done
  gpg --verify "$tb.asc" "$tb"
  gpg --output "$tb.sha256.verified" --verify "$tb.sha256"
  sha256sum --check "$tb.sha256.verified"
  log "unpacking $tb"
  tar xpf "$tb" --xattrs-include='*.*' --numeric-owner -C "$MNT"
  rm -f "$pointer" "$tb"*
  cd /
  mkdir -p "$MNT/efi" "$MNT/home"
  mount "$ESP" "$MNT/efi"
  mount "$HOME_P" "$MNT/home"
}

portage_config() {
  log "make.conf and /etc/portage"
  local mc="$MNT/etc/portage/make.conf" jobs
  jobs=$(nproc)
  sed -i 's/^COMMON_FLAGS=.*/COMMON_FLAGS="-march=native -O2 -pipe"/' "$mc"
  cat >>"$mc" <<EOF

# --- added by bootstrap.sh $(date -u +%F) (Handbook:AMD64) ---
MAKEOPTS="-j$jobs -l$((jobs + 1))"
USE="dist-kernel"
ACCEPT_LICENSE="-* @FREE @BINARY-REDISTRIBUTABLE"
GENTOO_MIRRORS="$GENTOO_MIRRORS"
GRUB_PLATFORMS="efi-64"
EOF
  if [ "$GETBINPKG" = 1 ]; then
    # shellcheck disable=SC2016
    echo 'FEATURES="${FEATURES} getbinpkg binpkg-request-signature"' >>"$mc"
  fi
  mkdir -p "$MNT/etc/portage/package.use" "$MNT/etc/portage/package.license" "$MNT/etc/portage/repos.conf"
  echo '*/* VIDEO_CARDS: -* amdgpu radeonsi nvidia' >"$MNT/etc/portage/package.use/00video_cards"
  echo 'sys-kernel/installkernel grub dracut' >"$MNT/etc/portage/package.use/installkernel"
  # generic (not host-only) initramfs: the first image is built inside the chroot under the LiveCD
  # kernel, so don't let dracut guess drivers from the live system. Delete this file later for slimmer images.
  mkdir -p "$MNT/etc/dracut.conf.d"
  printf 'hostonly="no"\n' >"$MNT/etc/dracut.conf.d/10-bootstrap.conf"
  if [ "$SYNC_TYPE" != rsync ] || [ "$SYNC_KEY_REFRESH" = no ]; then
    cp "$MNT/usr/share/portage/config/repos.conf" "$MNT/etc/portage/repos.conf/gentoo.conf"
    sed -i "s/^sync-type = .*/sync-type = $SYNC_TYPE/" "$MNT/etc/portage/repos.conf/gentoo.conf"
    if [ "$SYNC_KEY_REFRESH" = no ]; then
      # portage honours this for rsync/git syncs (skips WKD/keyserver refresh, warns about revocation checks);
      # webrsync-type syncs refresh inside gemato regardless -- use webrsync-offline for those
      echo 'sync-openpgp-key-refresh = no' >>"$MNT/etc/portage/repos.conf/gentoo.conf"
    fi
  fi
  if [ "$WEBRSYNC_NO_KEY_REFRESH" = 1 ] || [ "$SYNC_KEY_REFRESH" = no ]; then
    install_webrsync_offline
  fi
  if [ "$GETBINPKG" = 1 ]; then
    mkdir -p "$MNT/etc/portage/binrepos.conf"
    cat >"$MNT/etc/portage/binrepos.conf/gentoo.conf" <<EOF
[gentoo-x86-64-v3]
priority = 9999
sync-uri = $GENTOO_MIRROR/releases/amd64/binpackages/23.0/x86-64-v3/
verify-signature = true
location = /var/cache/binhost/gentoo-x86-64-v3

[gentoo]
priority = 9959
sync-uri = $GENTOO_MIRROR/releases/amd64/binpackages/23.0/x86-64/
verify-signature = true
location = /var/cache/binhost/gentoo
EOF
  fi
  cp --dereference /etc/resolv.conf "$MNT/etc/"
}

install_webrsync_offline() {
  log "installing /usr/local/sbin/webrsync-offline"
  mkdir -p "$MNT/usr/local/sbin"
  cat >"$MNT/usr/local/sbin/webrsync-offline" <<'EOF'
#!/usr/bin/env bash
# webrsync-offline -- emerge-webrsync without the WKD/keyserver key refresh (for networks where both are blocked).
# Fetches the newest daily snapshot from the first GENTOO_MIRRORS entry, verifies its detached signature against
# the release keys shipped by sec-keys/openpgp-keys-gentoo-release plus its md5, then lets emerge-webrsync unpack
# that exact, already verified file (--revert=<date> --no-pgp-verify).
# Trade-off: no online revocation check; the keys themselves are still updated through the keys package.
set -euo pipefail
KEYRING=/usr/share/openpgp-keys/gentoo-release.asc
[ -r "$KEYRING" ] || { echo "missing $KEYRING (sec-keys/openpgp-keys-gentoo-release)" >&2; exit 1; }
eval "$(portageq envvar -v DISTDIR GENTOO_MIRRORS)"
mirror=${GENTOO_MIRRORS%% *}; mirror=${mirror%/}
[ -n "$mirror" ] || { echo "GENTOO_MIRRORS is empty" >&2; exit 1; }
mkdir -p "$DISTDIR"
file=
for i in 0 1 2 3 4 5 6 7; do # newest snapshot on the mirror: today (UTC) or up to a week back, as emerge-webrsync does
  date=$(date -u -d "-$i day" +%Y%m%d)
  if curl -fsI --max-time 20 -o /dev/null "$mirror/snapshots/gentoo-$date.tar.xz.gpgsig"; then file="gentoo-$date.tar.xz"; break; fi
done
[ -n "$file" ] || { echo "no snapshot found under $mirror/snapshots/ for the last 8 days" >&2; exit 1; }
echo ">>> $file from $mirror (offline signature check, no key refresh)"
progress=-sS; [ -t 2 ] && progress=--progress-bar
for ext in .md5sum .gpgsig ""; do curl -fL "$progress" -o "$DISTDIR/$file$ext" "$mirror/snapshots/$file$ext"; done
GNUPGHOME=$(mktemp -d); export GNUPGHOME; trap 'rm -rf "$GNUPGHOME"' EXIT
gpg --quiet --import "$KEYRING"
gpg --verify "$DISTDIR/$file.gpgsig" "$DISTDIR/$file"
(cd "$DISTDIR" && md5sum -c "$file.md5sum")
emerge-webrsync --keep --no-pgp-verify --revert="$date"
rm -f "$DISTDIR/$file" "$DISTDIR/$file.gpgsig" "$DISTDIR/$file.md5sum"
EOF
  chmod 755 "$MNT/usr/local/sbin/webrsync-offline"
}

enter_chroot() {
  log "entering the chroot for phase 2"
  mkdir -p "$MNT/root/wx"
  cp "$HERE/bootstrap.sh" "$MNT/root/wx/"
  for f in config.env preflight.env secrets.env; do
    if [ -f "$HERE/$f" ]; then cp "$HERE/$f" "$MNT/root/wx/"; fi
  done
  {
    echo "ESP_UUID=$(blkid -s UUID -o value "$ESP")"
    echo "ROOT_UUID=$(blkid -s UUID -o value "$ROOT")"
    echo "HOME_UUID=$(blkid -s UUID -o value "$HOME_P")"
  } >"$MNT/root/wx/target.env"
  chmod 600 "$MNT"/root/wx/*.env
  if command -v arch-chroot >/dev/null; then
    arch-chroot "$MNT" /bin/bash /root/wx/bootstrap.sh --chroot
  else
    mount --types proc /proc "$MNT/proc"
    mount --rbind /sys "$MNT/sys" && mount --make-rslave "$MNT/sys"
    mount --rbind /dev "$MNT/dev" && mount --make-rslave "$MNT/dev"
    mount --bind /run "$MNT/run" && mount --make-slave "$MNT/run"
    chroot "$MNT" /bin/bash /root/wx/bootstrap.sh --chroot
  fi
}

finish() {
  log "unmounting"
  rm -f "$MNT/root/wx/secrets.env"
  umount -l "$MNT"/dev{/shm,/pts,} 2>/dev/null || true
  umount -R "$MNT"
  log "done: $STAGE3_FLAVOR on $DISK, host $TARGET_HOSTNAME, user ${TARGET_USER:-none}"
  echo "    first boot: eselect news read; emerge --sync; then the GPU driver (see README)"
  if [ "${REBOOT:-0}" = 1 ]; then reboot; else echo "    remove the install medium and run: reboot"; fi
}

# ============================================================================ phase 2: inside the chroot
phase2() {
  # shellcheck disable=SC1091
  set +u; source /etc/profile || true; set -u
  export PS1="(chroot) ${PS1:-}"
  # shellcheck disable=SC1091
  . /root/wx/target.env
  local E="emerge --verbose --quiet-build=y"

  if [ "$WEBRSYNC_NO_KEY_REFRESH" = 1 ]; then
    log "ebuild repository snapshot: offline-verified, no WKD/keyserver key refresh (WEBRSYNC_NO_KEY_REFRESH=1)"
    /usr/local/sbin/webrsync-offline
  else
    log "ebuild repository snapshot (emerge-webrsync via $GENTOO_MIRRORS)"
    emerge-webrsync
  fi
  # news items are deliberately left unread: run `eselect news read` after first boot

  log "profile"
  if [ -n "$PROFILE" ]; then eselect profile set "$PROFILE"; fi
  eselect profile show

  log "CPU_FLAGS_X86"
  $E --oneshot app-portage/cpuid2cpuflags
  echo "*/* $(cpuid2cpuflags)" >/etc/portage/package.use/00cpu-flags
  if [ "$GETBINPKG" = 1 ]; then getuto; fi

  log "@world"
  $E --update --deep --changed-use @world

  log "timezone $TIMEZONE, locale $LOCALE"
  ln -sf "../usr/share/zoneinfo/$TIMEZONE" /etc/localtime
  echo "$LOCALE UTF-8" >>/etc/locale.gen
  locale-gen
  printf 'LANG="%s"\nLC_COLLATE="C.UTF-8"\n' "$LOCALE" >/etc/env.d/02locale
  if [ "$INIT" = systemd ]; then printf 'LANG="%s"\n' "$LOCALE" >/etc/locale.conf; fi
  env-update
  # shellcheck disable=SC1091
  set +u; source /etc/profile || true; set -u

  # one emerge: with USE=dist-kernel, linux-firmware depends on virtual/dist-kernel, and installing it alone
  # would make portage satisfy that virtual with the source kernel (sys-kernel/gentoo-kernel). Requesting
  # gentoo-kernel-bin in the same call resolves the virtual to the binary kernel; linux-firmware's postinst
  # then regenerates the initramfs so the firmware ends up inside it (the handbook's reason for firmware-first).
  log "installkernel[grub,dracut] + gentoo-kernel-bin + linux-firmware (AMD microcode is inside linux-firmware)"
  $E sys-kernel/installkernel sys-kernel/gentoo-kernel-bin sys-kernel/linux-firmware

  log "fstab"
  cat >/etc/fstab <<EOF
# <fs>                                        <mountpoint>  <type>  <opts>              <dump> <pass>
UUID=$ROOT_UUID  /             xfs     defaults,noatime    0 1
UUID=$ESP_UUID                              /efi          vfat    umask=0077,tz=UTC   0 2
UUID=$HOME_UUID  /home         xfs     defaults,noatime    0 2
EOF

  log "hostname, hosts, dhcpcd"
  echo "$TARGET_HOSTNAME" >/etc/hostname
  cat >/etc/hosts <<EOF
127.0.0.1   $TARGET_HOSTNAME.localdomain $TARGET_HOSTNAME localhost
::1         $TARGET_HOSTNAME.localdomain $TARGET_HOSTNAME localhost
EOF
  $E net-misc/dhcpcd

  log "system tools"
  local pkgs="net-misc/chrony sys-fs/xfsprogs sys-fs/dosfstools sys-block/io-scheduler-udev-rules sys-apps/mlocate app-shells/bash-completion $EXTRA_PKGS"
  if [ "$INIT" = openrc ]; then pkgs="app-admin/sysklogd sys-process/cronie $pkgs"; fi
  # shellcheck disable=SC2086
  $E $pkgs

  log "services ($INIT)"
  if [ "$INIT" = openrc ]; then
    for s in dhcpcd sshd chronyd sysklogd cronie; do rc-update add "$s" default; done
    if [ "$KEYMAP" != us ]; then sed -i "s/^keymap=.*/keymap=\"$KEYMAP\"/" /etc/conf.d/keymaps; fi
    case $STAGE3_FLAVOR in desktop-*) dbus-uuidgen --ensure=/etc/machine-id ;; esac
  else
    systemd-machine-id-setup
    systemctl preset-all --preset-mode=enable-only
    systemctl enable dhcpcd sshd chronyd
    if [ "$KEYMAP" != us ]; then echo "KEYMAP=$KEYMAP" >/etc/vconsole.conf; fi
  fi

  log "GRUB (UEFI, ESP at /efi)"
  grub-install --efi-directory=/efi
  if [ "$GRUB_REMOVABLE" = 1 ]; then grub-install --efi-directory=/efi --removable; fi
  grub-mkconfig -o /boot/grub/grub.cfg

  log "accounts (hardened profiles print pam_passwdqc advice for weak passwords; enforce=none, so they are still set)"
  if [ -n "$ROOT_PASS" ]; then echo "root:$ROOT_PASS" | chpasswd; else log "WARNING: no ROOT_PASS given, root stays locked"; fi
  if [ -n "$TARGET_USER" ]; then
    useradd -m -G users,wheel,audio,video -s /bin/bash "$TARGET_USER"
    if [ -n "$USER_PASS" ]; then echo "$TARGET_USER:$USER_PASS" | chpasswd; fi
    if [ -n "$AUTHORIZED_KEY" ]; then
      install -d -m 700 -o "$TARGET_USER" -g "$TARGET_USER" "/home/$TARGET_USER/.ssh"
      printf '%s\n' "$AUTHORIZED_KEY" >"/home/$TARGET_USER/.ssh/authorized_keys"
      chmod 600 "/home/$TARGET_USER/.ssh/authorized_keys"
      chown "$TARGET_USER:" "/home/$TARGET_USER/.ssh/authorized_keys"
    fi
    if command -v sudo >/dev/null; then
      install -d -m 750 /etc/sudoers.d # not shipped by the sudo package
      grep -qE '^@includedir /etc/sudoers.d' /etc/sudoers || echo '@includedir /etc/sudoers.d' >>/etc/sudoers
      echo '%wheel ALL=(ALL:ALL) ALL' >/etc/sudoers.d/wheel
      chmod 0440 /etc/sudoers.d/wheel
      visudo -c -q
    fi
  fi
  rm -f /root/wx/secrets.env
  log "phase 2 complete"
}

# ============================================================================ main
if [ "${1:-}" = --chroot ]; then
  phase2
  exit 0
fi
gate
confirm
set_clock
partition
format
stage3
portage_config
enter_chroot
finish
