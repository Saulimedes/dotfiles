# GPG: Pin SSH_AUTH_SOCK to default ~/.gnupg gpg-agent (SSH key lives there)
if type -q gpgconf
    set -gx _GPG_AGENT_SSH_SOCK (GNUPGHOME=~/.gnupg gpgconf --list-dirs agent-ssh-socket)
end

# PATH (fish_add_path deduplicates automatically, ignores non-existent dirs)
# NixOS: these aren't always inherited outside a graphical login session
# (e.g. a non-interactive SSH command), and fish_user_paths isn't reliably
# picked up there either, so set them directly instead.
if test -d /run/current-system/sw/bin
    set -gx PATH /run/current-system/sw/bin /etc/profiles/per-user/$USER/bin $PATH
end
fish_add_path $HOME/.local/bin $HOME/.bin $HOME/.krew/bin $HOME/bin $HOME/Applications
fish_add_path /var/lib/flatpak/exports/bin $HOME/.cargo/bin /usr/local/bin
# Drop entries that do not exist (kubectl warns about each one in `plugin list`)
set -gx PATH (for p in $PATH; test -d $p; and echo $p; end)

# Flatpak XDG integration
if type -q flatpak
    set -q XDG_DATA_DIRS; or set -l XDG_DATA_DIRS /usr/local/share:/usr/share
    set -gx XDG_DATA_DIRS "/var/lib/flatpak/exports/share:$HOME/.local/share/flatpak/exports/share:$XDG_DATA_DIRS"
end

# GPG agent: route SSH through gpg-agent (same as .zprofile, which fish never reads)
set -q XDG_RUNTIME_DIR; or set -l XDG_RUNTIME_DIR /run/user/(id -u)
set -gx SSH_AUTH_SOCK "$XDG_RUNTIME_DIR/gnupg/S.gpg-agent.ssh"

# Exports
set -gx EDITOR "emacsclient -t -a ''"
set -gx VISUAL "emacsclient -c -a ''"
set -gx ALTERNATE_EDITOR ""
set -gx SUDO_EDITOR "emacsclient -t"
set -gx INSIDE_EMACS 1
set -gx RIPGREP_CONFIG_PATH "$HOME/.config/ripgrep/ripgreprc"

# FZF
set -gx FZF_DEFAULT_COMMAND 'rg --files --follow --no-messages'
set -gx FZF_DEFAULT_OPTS '--height 40% --layout=reverse --color=fg:7,bg:-1,hl:4,fg+:7,bg+:-1,hl+:4'
set -gx FZF_ALT_C_OPTS "--preview 'eza -l --group-directories-first {} | head -200'"

# AI widget system prompt (used by _ai_toggle_widget, bound to Ctrl+O)
set -gx _AI_SYSTEM_PROMPT "You are a fish shell command generator on NixOS. Rules:
- Output ONLY the command. No explanation, no markdown, no code fences, no comments.
- If the input is a natural language prompt, generate the appropriate command.
- If the input is a command with errors (typos, wrong flags, bad syntax), output the corrected command.
- If multiple commands are needed, chain them with && or pipes.
- Prefer common tools: eza over ls, bat over cat, rg over grep, fd over find.
- Respond with nothing but the command."

## Tool integrations
if type -q zoxide
    zoxide init --cmd cd fish | source
end
if type -q direnv
    direnv hook fish | source
end
if type -q starship
    starship init fish | source
end

# FZF shell integration (Ctrl-T, Alt-C). Before atuin on purpose: fzf also
# binds Ctrl-R, and zsh has atuin there.
if type -q fzf
    fzf --fish 2>/dev/null | source
end

if type -q atuin
    atuin init fish --disable-up-arrow | source
end

# Completions for kubectl live in completions/*.fish: fish loads
# them on the first Tab instead of spawning both tools on every shell start
# (that was ~70 ms). opencode's `completion` only emits bash/zsh scripts.

# GPG TTY (required for pinentry-tty), kept current before each command.
# Skipped inside Claude Code sessions, like zsh, so gpg-agent's pinentry TTY
# isn't redirected away from the user's real terminal.
if test -z "$CLAUDECODE"; and type -q tty
    set -gx GPG_TTY (tty)
    function _gpg_update_default_agent_tty --on-event fish_preexec
        gpg-connect-agent --homedir ~/.gnupg UPDATESTARTUPTTY /bye &>/dev/null
    end
end

# Aliases
alias e $EDITOR
alias cp "cp -airv"
alias cat bat
alias dd "sudo dd status=progress bs=4M oflag=sync"
alias fdisk "sudo fdisk -l"
alias mkdir "mkdir -p"
alias nohist "fish --private"
alias back prevd
alias ls "ls --color=auto"
alias la "eza -a --group-directories-first"
alias ll "eza -la --group-directories-first --icons"
alias l "eza -la --group-directories-first --icons"
alias l. "eza -a | grep -E '^\\.'"
alias lg "eza -l --group-directories-first --ignore-glob='.git' --icons"
alias lt "eza -T --group-directories-first --level=4"
alias mv "mv -iv"
alias rm "rm -rf"
alias ln "ln -vi"
alias rg "rg --color always"
alias getip "curl -s -4 ifconfig.me"
alias getip6 "curl -s -6 ifconfig.me"
alias docker podman
alias ff fastfetch
alias ".." "cd .."
alias "..." "cd ../.."
alias ".3" "cd ../../.."
alias "...." ".3"
alias ".4" "cd ../../../.."
alias "....." ".4"
alias ".5" "cd ../../../../.."
alias "......" ".5"
