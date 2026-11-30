# Changelog

Protocol of changes made outside a plain commit message — what moved, why, and
how to undo it. Newest first.

---

## 2026-09-15 — Homebrew ruby over the system one

### Problem

`ruby` resolved to `/usr/bin/ruby` (2.6.10p210, Apple's, EOL and unshipped since
macOS 26) even though `brew install ruby` had put 4.0.7 in `/opt/homebrew/bin`.

Root cause was PATH *order*, not a missing entry. `config.fish` appended:

```fish
set -gx PATH $PATH /opt/homebrew/bin
```

`/etc/paths` seeds `/usr/bin` into PATH before fish reads any config, so
appending put Homebrew *behind* the system dirs. Everything Apple also ships
lost the lookup:

| tool | won (`/usr/bin`) | lost (`/opt/homebrew/bin`) |
| --- | --- | --- |
| ruby, gem, irb, bundle, bundler, rake, erb, ri, rdoc | 2.6.10 | 4.0.7 |
| python3, pip3 | 3.9.6 | 3.14.7 |
| jq | 1.7.1-apple | 1.8.2 |
| openssl | LibreSSL 3.3.6 | OpenSSL 3.6.4 |

A second, independent bug lived in `~/.env.fish`:

```fish
fish_add_path /opt/homebrew/lib/ruby/gems/4.0.7/bin
```

Gem dirs are named for ruby's **ABI** version — `major.minor.0`, so `4.0.0` —
never the patch version. `4.0.7` does not exist, and `fish_add_path` silently
drops paths that are not on disk, so the line had always been a no-op with no
error to notice.

### Changes

**1. `config.fish` (tracked) — Homebrew ahead of the system dirs**

```diff
-set -gx PATH $PATH /opt/homebrew/bin
+# NB: prepended, not appended - /etc/paths puts /usr/bin ahead of us and macOS
+# ships its own ruby (2.6.10, EOL), python3, jq and openssl there; brew's must win
+set -gx PATH /opt/homebrew/bin $PATH
+# gem executables are not linked into /opt/homebrew/bin, so the gemdir needs its
+# own entry. It is ruby's ABI version (major.minor.0), not the patch version -
+# bump on a ruby minor upgrade; `gem environment gemdir` prints the live value
+set -gx PATH /opt/homebrew/lib/ruby/gems/4.0.0/bin $PATH
```

Scope was a deliberate call: prepending all of `/opt/homebrew/bin` rather than
just `/opt/homebrew/opt/ruby/bin` fixes python3/jq/openssl in the same line and
matches what `brew shellenv` does. Homebrew assumes it is early in PATH.

Kept the existing `set -gx` style — `fish_add_path` was measured at ~20x the
per-shell cost for dedupe that is not needed here (see the NB above these lines),
and its skip-if-missing behaviour is exactly what hid the gemdir bug.

The gemdir is prepended too, so `gem install rake` beats the rake bundled with
ruby itself. Note it does not exist until the first gem with an executable is
installed; a plain `set -gx` adds it regardless, which is the point.

**2. `~/.env.fish` (untracked, machine-local) — dropped the dead line**

Removed `fish_add_path /opt/homebrew/lib/ruby/gems/4.0.7/bin`, left a comment
pointing at `config.fish`. This file is sourced on the last line of
`config.fish` and `fish_add_path` prepends, so anything here outranks the repo
config — worth remembering when a PATH entry misbehaves. Its secrets
(`SOLANA_*_RPC`) were left alone.

**3. `~/.config/fish/config.fish` (live copy) — same patch applied**

See the drift note below: the live file is *not* a symlink to this repo, so the
repo edit alone would have changed nothing in a real shell.

### Verification

Clean login shell, `env -i`:

```
$PATH[1]  /opt/homebrew/lib/ruby/gems/4.0.0/bin
$PATH[2]  /opt/homebrew/bin
ruby gem irb bundle rake erb python3 jq openssl  ->  all /opt/homebrew/bin
ruby 4.0.7 (2026-09-15 revision 229531a6cf) +PRISM [arm64-darwin24]
```

- `gem environment gemdir` = the hardcoded `4.0.0` path, exact match.
- `fish -n` clean on all three files.
- `infect.rb` and `.irbrc` load without error under 4.0.7 (both were written
  against 2.x; the `Pathname#*` override, `.()` call syntax and `IRB.conf`
  prompt keys all still hold).

### Known, not fixed — needs a decision

- **`~/.config/fish/config.fish` has drifted from the repo copy.** `infect.rb`
  has no fish module, so the config was deployed by hand once and diverged. The
  live copy is missing the `fzf-file-widget-relative` C-t widget, the
  `title_ns_dirs` logic and the `carc` alias, and carries a Docker Desktop
  `export PATH=...` block the repo copy lacks. Both copies were patched
  identically here rather than syncing, to keep the ruby change from smuggling
  in a C-t behaviour change. The real fix is a `module Fish` in `infect.rb`
  symlinking `config.fish` into `~/.config/fish/` the way `Nvim.()` does.
- **`fns.fish` is not sourced anywhere** — neither config references it, so
  `transcribe` and `gc` are not defined in a live shell.
- **zsh does not get Homebrew on PATH at all.** `.zshrc` has no `brew shellenv`
  and no `/opt/homebrew` line, so `ruby` there is still 2.6.10. Left alone since
  fish is the login shell; the fix is `eval (brew shellenv)` equivalent in
  `.zshrc`.
- **Gem `--user-install` dir** `~/.local/share/gem/ruby/4.0.0/bin` is not on
  PATH. Only matters if `gem install --user-install` is used; the brew prefix is
  user-writable, so the default install needs no sudo and lands in the gemdir
  already added.

### Rollback

```fish
# config.fish and ~/.config/fish/config.fish: replace both added lines with
set -gx PATH $PATH /opt/homebrew/bin
# ~/.env.fish: nothing to restore, the removed line was a no-op
```
