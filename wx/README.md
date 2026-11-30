# wx — Gentoo bootstrap for the workstation

Unattended Gentoo AMD64 install driven from this Mac against the Gentoo LiveCD, following the
current [Handbook:AMD64](https://wiki.gentoo.org/wiki/Handbook:AMD64) (UEFI, GRUB, distribution
kernel, ESP mounted at `/efi`).

| file            | where it runs | what it does |
| --------------- | ------------- | ------------ |
| `.env`          | Mac (gitignored) | `GENTOO_HOST`, `GENTOO_USER`, `GENTOO_PASS` of the LiveCD |
| `config.env`    | both          | disk layout, stage3 flavor, hostname, user, timezone, extra packages |
| `deploy.sh`     | Mac           | pushes the scripts, runs preflight, runs bootstrap in tmux |
| `preflight.sh`  | LiveCD        | probes only public sources: mirrors, signed stage3 files, snapshots, rsync/git, NTP, keyserver, binhost; writes `preflight.env` |
| `bootstrap.sh`  | LiveCD        | local checks (UEFI, Secure Boot, efivars, disk, tools), phase 1 on the live medium, phase 2 inside the chroot |
| `remote.sh`     | Mac           | runs a script as root on the *installed* box (`WX_HOST`/`WX_USER` in `.env`), foreground or detached tmux, fetches `/var/log/wx/*.log` into `logs/` |
| `docker.sh`     | installed box | `check`: kernel options (moby list), cgroup v2, xfs ftype, portage plan, registries; `install`: emerge docker + cli + buildx + compose (+ nvidia-container-toolkit), daemon.json, OpenRC service, docker group, hello-world and GPU smoke tests; logs to `/var/log/wx/` |
| `nvidia.sh`     | installed box | `check`: NVIDIA requirements (GPU, kernel config, dist-kernel, Secure Boot, portage, sources); `install`: package.use, fetch, emerge, initramfs, live nouveau->nvidia switch, `nvidia-smi`; logs to `/var/log/wx/` |

## Run

```sh
./deploy.sh preflight   # public sources only; must end with 0 failures; writes preflight.env (mirror, sync type, NTP method, stage3 path)
./deploy.sh bootstrap   # asks you to type the disk name, then installs inside tmux session "gentoo"
./deploy.sh attach      # if the SSH session dropped
./deploy.sh unattended  # no prompt, detached tmux; then ./deploy.sh log and ./deploy.sh fetch-log
```

`bootstrap.sh` refuses to run without a passing `preflight.env`, then checks the machine itself (UEFI mode,
Secure Boot off, writable efivars, tools, target disk) before asking for confirmation. Re-run preflight after
every LiveCD reboot (RAM is wiped) or network change.

## Layout produced

| partition   | size  | type            | fs   | mount   |
| ----------- | ----- | --------------- | ---- | ------- |
| nvme0n1p1   | 1G    | EFI System      | vfat | `/efi`  |
| nvme0n1p2   | 800G  | Linux root x86-64 | xfs | `/`     |
| nvme0n1p3   | rest  | Linux /home     | xfs  | `/home` |

No swap (96G RAM). `KEEP_HOME=1` in `config.env` keeps p3 on a reinstall.

## What preflight works around

| blocked                         | alternative chosen automatically |
| ------------------------------- | -------------------------------- |
| `distfiles.gentoo.org`          | next reachable official HTTPS mirror becomes `GENTOO_MIRRORS` (stage3, snapshots, distfiles) |
| `rsync://` (tcp/873)            | `sync-type = webrsync` in repos.conf, `emerge --sync` uses HTTPS snapshots |
| NTP (udp/123)                   | clock set from the mirror's HTTPS `Date` header |
| keyservers / WKD (stage3 step)  | never needed: stage3 signatures verify against the keys shipped on the LiveCD, fingerprints checked against gentoo.org/downloads/signatures |
| keyservers / WKD (portage)      | not automatic, two explicit knobs in `config.env`: `WEBRSYNC_NO_KEY_REFRESH=1` makes the one-time `emerge-webrsync` verify the snapshot offline against the bundled key; `SYNC_KEY_REFRESH=no` writes `sync-openpgp-key-refresh = no` for later `emerge --sync`. Either also installs `/usr/local/sbin/webrsync-offline`, needed because webrsync-type syncs refresh inside gemato regardless. Preflight tells you when both are needed |

Stage3 verification: the `latest-stage3-*.txt` pointer, the tarball `.asc` and the `.sha256` are all
checked with gpg against the bundled Automated Weekly Release Key before anything is unpacked.

## After first boot

Log in as the configured user with your SSH key (`ssh hrls@wx`, root has no remote password login); `sudo` works for `wheel`.
The hardened profile's pam_passwdqc only warns about weak passwords (`enforce=none`); pick stronger ones with `passwd` when convenient.

```sh
eselect news read
emerge --sync
```

## NVIDIA driver (RTX PRO 4500 Blackwell)

```sh
./remote.sh run nvidia.sh check      # requirements report, read-only
./remote.sh bg  nvidia.sh install    # detached; ./remote.sh tail to follow, ./remote.sh logs to save the protocol
```

`nvidia.sh install` writes `x11-drivers/nvidia-drivers X wayland -tools` to `/etc/portage/package.use/nvidia`, adds any
USE change portage asks for on dependencies (only USE, never masks or keywords), fetches first so a blocked host fails
early, emerges, makes sure the initramfs carries the nouveau blacklist, unloads nouveau, loads nvidia and runs
`nvidia-smi`. Knobs: `NVIDIA_USE` (add `tools` for nvidia-settings once a desktop exists, `abi_x86_32` for Steam/Wine),
`PERSISTENCED=1` for headless/compute. >=595 always builds the open kernel module, which Blackwell requires; nvidia-drm
modeset is on by default there. The "module verification failed ... tainting kernel" dmesg line is the unsigned module
under a kernel built with MODULE_SIG (not enforced) and is expected without USE=modules-sign.

## Docker (Engine 29, compose v5, buildx, NVIDIA container toolkit)

```sh
./remote.sh run docker.sh check      # requirements report, read-only
./remote.sh bg  docker.sh install    # detached; ./remote.sh tail to follow, ./remote.sh logs to save the protocol
```

What `docker.sh install` does, in order (each step is in the log, so it can be replayed by hand):

1. **Kernel**: verifies the moby "generally necessary" options (namespaces, cgroups, netfilter, veth/bridge, overlayfs) and
   the optional ones from `/boot/config-$(uname -r)`; the dist-kernel has them all. cgroup v2 must be the unified
   hierarchy at `/sys/fs/cgroup` (OpenRC default here; otherwise `rc_cgroup_mode="unified"` in `/etc/rc.conf`).
2. **Storage**: `/var/lib/docker` lands on the root xfs, which needs `ftype=1` for overlay2 (set by the handbook mkfs).
3. **Portage**: `emerge --fetchonly` then `emerge app-containers/docker docker-cli docker-buildx docker-compose`, plus
   `app-containers/nvidia-container-toolkit` when the nvidia driver is loaded (`NVIDIA_CTK=auto`). 16 packages, the
   Go toolchain included, about 3 minutes on this box. Docker USE: `container-init overlay2 seccomp`.
4. **daemon.json**: optional `REGISTRY_MIRRORS` (Docker Hub blocked? e.g. `https://dockerhub.timeweb.cloud`), then
   `nvidia-ctk runtime configure --runtime=docker` registers the `nvidia` runtime.
5. **Service**: `rc-update add docker default; rc-service docker start` (containerd starts as its dependency).
6. **Group**: `usermod -aG docker $DOCKER_USER` -- root-equivalent access to the host; rootless mode is the alternative.
   The new group reaches only *new* logins: shells and tmux servers started before the change keep their old
   supplementary groups (`id` shows no `docker`, the socket answers `permission denied`). Either `newgrp docker`
   in that shell, or start a fresh SSH login **and a fresh tmux server** (`tmux kill-server` or `tmux -L new`);
   panes opened inside an old tmux inherit the server's groups no matter how you logged in.
7. **Verification**: `docker version`, `docker info` (storage overlayfs, cgroup v2, runtimes runc + nvidia, firewall backend
   iptables), `docker compose version`, `docker buildx version`, `/usr/share/docker/contrib/check-config.sh` (only the
   ZFS items are "missing"), `docker run --rm hello-world`, and `docker run --rm --gpus all ubuntu:24.04 nvidia-smi`.

Registry reachability (Docker Hub registry/auth/CDN, ghcr.io, nvcr.io) is probed from the box in `check`.
