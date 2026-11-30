set -gx src $HOME/src

# Terminal tab/window title.
# Usage:
#   title my project   set the title to "my project"
#   dt                 set the title to the current dir basename
#   set -e custom_title  clear the title (falls back to auto)
# Auto: inside ~/src show the project root basename (~/src/foo/bar -> foo);
# dirs in $title_ns_dirs are namespaces, so ~/src/debridge/api/x -> api.
# Elsewhere fall back to shortened pwd.
# Note: fish calls fish_title before each prompt and wraps the output in the
# OSC set-title escape itself, so we just echo the text (no raw escapes).
# TODO: make src working the same way as there are no differences
set -g title_ns_dirs debridge

function fish_title
    if set -q custom_title[1]
        echo -- $custom_title
        return
    end
    if string match -q "$src/*" -- $PWD
        set -l parts (string split / -- (string replace -- "$src/" '' $PWD))
        if contains -- $parts[1] $title_ns_dirs; and set -q parts[2]
            echo -- $parts[2]
        else
            echo -- $parts[1]
        end
        return
    end
    echo -- (prompt_pwd)
end

function title
    set -gx custom_title $argv
end

function dt
    set -gx custom_title (basename $PWD)
end

# repeat the last command (zsh `r` = fc -e -); skips the `r` invocation itself,
# so it works whether or not fish has already pushed `r` onto $history.
function r --description 'repeat the last command'
    for cmd in $history
        if test (string trim -- $cmd) != r
            eval $cmd
            # TODO: exempt itself from the history
            return
        end
    end
    echo 'r: no previous command' >&2
    return 1
end

# NB(fish-shell 4.8.1): a `path` helper shadowed the fish builtin (broke man/help and fzf's C-t),
# plain `set -gx` on purpose - `fish_add_path` is ~20x slower per shell start for dedupe we don't need
# NB: prepended, not appended - /etc/paths puts /usr/bin ahead of us and macOS
# ships its own ruby (2.6.10, EOL), python3, jq and openssl there; brew's must win
set -gx PATH /opt/homebrew/bin $PATH
# gem executables are not linked into /opt/homebrew/bin, so the gemdir needs its
# own entry. It is ruby's ABI version (major.minor.0), not the patch version -
# bump on a ruby minor upgrade; `gem environment gemdir` prints the live value
set -gx PATH /opt/homebrew/lib/ruby/gems/4.0.0/bin $PATH
set -gx PATH $PATH $HOME/.cargo/bin
set -gx PATH $PATH $HOME/.local/bin

set -gx PATH $PATH $HOME/.local/share/solana/install/active_release/bin

set -gx EDITOR nvim
set -gx LSCOLORS Exfxcxdxbxegedabagacad

# C-t file picker aware of the path prefix under cursor.
# `cat ~/src/do` + C-t: fd walks ~/src with fzf query `do`; the pick is
# inserted with the prefix kept as typed — `~` and `$vars` stay unexpanded
# (`cat $src/nv` -> `cat $src/nvim/init.vim`). A dead prefix (`~/src/nvi/x`)
# reports an error instead of silently searching elsewhere.
# C-r inside the picker toggles to the git root of the searched dir and
# back: the list then covers the whole project, each entry expressed
# relative to the searched dir (`../…` via git rev-parse --show-cdup used
# as the fd search path), so inserts keep the typed prefix untouched and
# climb up through `..` parent links.
# Builds on helpers defined by `fzf --fish | source`:
#   __fzf_parse_commandline  expands the token (fish >= 4: `~` and `$vars`),
#     walks up to the longest existing dir and splits off a leading `-opt=`
#     prefix (so `--file=~/src/` works too);
#   __fzf_defaults           honors $FZF_CTRL_T_OPTS, $FZF_TMUX_HEIGHT etc.
# TODO: fzf-tmux support (run via __fzfcmd, which honors $FZF_TMUX*)
function fzf-file-widget-relative -d 'C-t honoring the path prefix under cursor'
    set -l parsed (__fzf_parse_commandline)
    set -l dir (string unescape -- $parsed[1])
    set -l fzf_query ''
    set -l opt_prefix ''
    set -q parsed[2]; and set fzf_query (string unescape -- $parsed[2])
    set -q parsed[3]; and set opt_prefix (string unescape -- $parsed[3])

    # the token as typed, minus the -opt= prefix: it is reinserted verbatim
    set -l token (commandline -t)
    set -l typed (string sub -s (math (string length -- "$opt_prefix") + 1) -- "$token")

    # typo in the dir part: the walk-up left a `/` in the query (mid-path
    # component) or a non-empty query behind a trailing slash (last one)
    if string match -q -- '*/*' "$fzf_query"
        or begin; test -n "$fzf_query"; and string match -q -- '*/' "$typed"; end
        echo
        echo "C-t: no such directory: "(string replace -r -- '[^/]*$' '' "$typed") >&2
        commandline -f repaint
        return 1
    end

    set -l typed_dir (string replace -r -- '[^/]*$' '' "$typed")
    if test -z "$fzf_query"; and test "$dir" != '.'; and not string match -q -- '*/' "$typed"
        set typed_dir "$typed"/ # the whole token is a dir typed without the slash
    end

    # both list sources are fixed sh command lines; the varying values
    # travel as exported vars, so no shell-quoting of paths is needed
    set -lx _fzf_ctrt_dir $dir
    set -l fd_cmd 'fd --type file --type directory --hidden --follow --print0'
    set -lx FZF_DEFAULT_COMMAND "$fd_cmd --strip-cwd-prefix --base-directory \"\$_fzf_ctrt_dir\""

    # C-r toggle, all fzf-native: $FZF_PROMPT carries the current context,
    # transform flips prompt + list source (see fzf ADVANCED.md, "Toggling
    # between data sources").
    # TODO: on accept the whole token is replaced (commandline -rt), so the
    # `..` climb could instead be collapsed into the typed prefix
    # (`$src/dots/nvim/../config.fish` -> `$src/dots/config.fish`, cf.
    # `path normalize`) — textually safe only while the `..`s do not cross
    # into the unexpanded `~`/`$var` part of the prefix.
    set -l binds
    set -lx _fzf_ctrt_cdup (git -C $dir rev-parse --show-cdup 2>/dev/null | string trim -r -c /)
    set -lx _fzf_ctrt_root_cmd "$fd_cmd --base-directory \"\$_fzf_ctrt_dir\" . \"\$_fzf_ctrt_cdup\""
    if test -n "$_fzf_ctrt_cdup" # inside a repo and not at its root already
        # hotkey hint in the haunt style; it flips along with the context
        set binds --header '[C-r]oot' --bind 'ctrl-r:transform:[ "$FZF_PROMPT" = "git> " ] && echo \'change-prompt(> )+change-header([C-r]oot)+reload(eval "$FZF_DEFAULT_COMMAND")\' || echo \'change-prompt(git> )+change-header([C-r]eturn)+reload(eval "$_fzf_ctrt_root_cmd")\''
    end

    set -lx FZF_DEFAULT_OPTS (__fzf_defaults \
        "--reverse --scheme=path" \
        "--multi $FZF_CTRL_T_OPTS --read0 --print0")
    set -lx FZF_DEFAULT_OPTS_FILE

    set -l result (fzf --query=$fzf_query --prompt '> ' --with-shell 'sh -c' $binds | string split0)

    if test -n "$result"
        commandline -rt -- (string join -- ' ' "$opt_prefix$typed_dir"(string escape -n -- $result))' '
    end
    commandline -f repaint
end

if status is-interactive
    alias a 'ls -oAhFG'
    alias g git
    alias e nvim
    alias car cargo
    alias carc 'cargo clippy'
    alias t 'nnn -HoUC'
    # alias unset 'set -e'

    alias cdr 'cd (git rev-parse --show-toplevel)'

    [ -f /opt/homebrew/share/autojump/autojump.fish ]; and source /opt/homebrew/share/autojump/autojump.fish

    # https://github.com/junegunn/fzf
    fzf --fish | source
    set -gx FZF_DEFAULT_OPTS '--no-separator --tabstop=4'
    bind ctrl-t fzf-file-widget-relative
    # bind ctrl-j fzf-cd-widget # TODO: fix gnvi false-fire when Sublime Merge open it
end


source ~/.env.fish 2>/dev/null
