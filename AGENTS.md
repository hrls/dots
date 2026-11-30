# AGENTS.md

Personal dotfiles + unattended Gentoo workstation bootstrap (`wx/`). There is no build, test, or lint pipeline — verification is syntax checks and headless runs.

## Layout

- `infect.rb` — the installer (Ruby). Symlinks repo configs into `$HOME` with `force: true`. Running it on a live machine overwrites the user's environment; do not run it casually. Note `Vim.()` is defined but never called.
- `config.fish` — fish is the login shell. `.zshrc` + `zsh/` are secondary (zsh has no Homebrew PATH).
- `emacs/` — `init.el` entrypoint; other `*.el` land in `~/.emacs.d/elisp`; flycheck is a fork pinned to a branch (`Emacs.patches`).
- `nvim/` — symlinked wholesale to `~/.config/nvim`; `init.vim` (vimscript) + `nvim/lua`.
- `scripts/` — CLI utilities (`gnvi`, `haunt`) symlinked to `~/.local/bin`.
- `docker/Env.dockerfile` — built by CI on `master` push → Docker Hub `hrls/env:latest` (`.github/workflows/images.yml`).
- `wx/` — Gentoo install driven from this Mac; read `wx/README.md` before touching it.

## Drift traps (repo copy ≠ live copy)

- `config.fish` is NOT deployed by `infect.rb` (no Fish module). The live file is `~/.config/fish/config.fish`, a real file that has drifted from the repo. Patching only the repo changes nothing in a real shell — patch both (see CHANGELOG 2026-09-15).
- `fns.fish` is not sourced anywhere (`transcribe`, `gc` are undefined in live shells).
- `~/.env.fish` is untracked, machine-local, holds secrets (`SOLANA_*_RPC`), is sourced last by `config.fish`, and prepends to PATH — so it outranks repo config. Never commit or edit it.

## fish / PATH rules

- PATH entries in `config.fish` use plain `set -gx`, never `fish_add_path` (measured ~20x slower per shell start; its skip-if-missing behaviour silently hid a real bug — see the NB comment there).
- `/opt/homebrew/bin` and the ruby gemdir must be PREPENDED, not appended: `/etc/paths` puts `/usr/bin` first and macOS ships EOL ruby/python3/jq/openssl there.
- The gemdir path is ruby's ABI version (`major.minor.0` → `4.0.0`), not the patch version. Bump on a ruby minor upgrade; `gem environment gemdir` prints the live value.
- Do not reintroduce a `path` helper function — it shadows the fish builtin (broke man/help and fzf's C-t).

## CHANGELOG.md protocol

Nontrivial changes get a dated entry with: problem, changes (with diffs), verification, known-not-fixed, rollback. Plain mechanical changes are fine as commit messages only.

## wx/ (Gentoo)

- Requires gitignored `wx/.env` (`GENTOO_HOST`/`GENTOO_USER`/`GENTOO_PASS`). `preflight.env`, `secrets.env`, `logs/` are gitignored — never commit them.
- Order matters: `./deploy.sh preflight` must end with 0 failures before `bootstrap`. Re-run preflight after every LiveCD reboot (RAM wipe) or network change.
- `remote.sh` targets the installed box (`WX_HOST`/`WX_USER` in `.env`): `run` / `bg` / `tail` / `logs`.

## Verification

- fish: `fish -n <file>` · ruby: `ruby -c infect.rb` · bash: `bash -n wx/*.sh` · nvim lua: headless one-liners (worked examples in `.claude/settings.local.json`).
- `infect.rb` uses `Module.()` call syntax and a local `Pathname#*` override — keep both when extending it.
