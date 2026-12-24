# nix specific locale setting
# taken from: https://gist.github.com/peti/2c818d6cb49b0b0f2fd7c300f8386bc3
if [ -e /home/rickylson/.nix-profile/etc/profile.d/nix.fish ]
    source /home/rickyson/.nix-profile/etc/profile.d/nix.fish
    export LOCALE_ARCHIVE_2_27="$(nix-build --no-out-link "<nixpkgs>" -A glibcLocales)/lib/locale/locale-archive"
    export LOCALE_ARCHIVE="/usr/lib/locale/locale-archive"
    export LOCALE_ARCHIVE_2_11="/etc/locale.gen"
end

# Fundle
if not functions -q fundle; eval (curl -sfL https://git.io/fundle-install); end

fundle plugin 'edc/bass'
fundle plugin 'jorgebucaran/autopair.fish'
fundle plugin 'PatrickF1/fzf.fish'
fundle plugin 'jorgebucaran/nvm.fish'
# fundle plugin 'oh-my-fish/plugin-pyenv'
fundle plugin 'jorgebucaran/replay.fish'
fundle plugin 'reitzig/sdkman-for-fish'

fundle init

# Fish Title
function fish_title
    # Looks like ~/d/fish: git log
    # or /e/apt: fish
    set -l argTitle ""
    if test -n "$argv"
        set argTitle ": $argv"
    end

    echo "$(fish_prompt_pwd_dir_length=1 prompt_pwd) $argTitle - fish";
end

fish_add_path --universal ~/bin
fish_add_path --universal ~/.local/bin
fish_add_path --universal ~/go/bin
fish_add_path --universal /Users/rickyson/Library/Application\ Support/Coursier/bin
fish_add_path --universal /usr/local/opt/libpq/bin
fish_add_path --universal /usr/local/opt/openssl@1.1/bin
fish_add_path --universal /Users/rickyson/opensource/kotlin-language-server/server/build/install/server/bin
fish_add_path --universal ~/.cargo/bin
fish_add_path --universal /Users/rickyson/opensource/mermaid-cli/node_modules/.bin

set -Ux YDOTOOL_SOCKET /tmp/.ydotool_socket
set -Ux LANG 'en_US.UTF-8'
set -Ux LC_ALL 'en_US.UTF-8'
set -Ux EDITOR 'emacsclient -r'
set -Ux LESS "-g -i -M -R -w -z-4"
set -Ux BAT_PAGER "less -RF"
set -Ux STARSHIP_CONFIG "~/.config/starship/starship.toml"
set -Ux npm_config_prefix "$HOME/.local"
set -Ux NODE_VERSION_PREFIX v
set -Ux NODE_VERSIONS {$HOME/.local/share/nvm}
set -Ux NODE_OPTIONS "--max-old-space-size=2048"
set -Ux RIPGREP_CONFIG_PATH "$HOME/.config/ripgrep/ripgreprc"
# set -Ux DOCKER_HOST "unix://$XDG_RUNTIME_DIR/podman/podman.sock"
set -Ux GEM_HOME "$(gem env user_gemhome)"

fish_add_path --universal "$GEM_HOME/bin" 

alias grep=rg
alias ls="eza --icons"

abbr --add rm rmtrash
abbr --add rmdir rmdirtrash

if status is-interactive
    # Commands to run in interactive sessions can go here
    starship init fish | source
    # direnv hook fish | source
    atuin init fish | source
    # atuin init fish | source
    # rbenv init - | source
end

# Created by `pipx` on 2023-11-23 18:52:18
set PATH $PATH /home/rickyson/.local/bin

# Ghostel fish - add to ~/.config/fish/config.fish:
string match -qr '^ghostel(,|$)' -- "$INSIDE_EMACS"; and source "$EMACS_GHOSTEL_PATH/etc/shell/ghostel.fish"

if test -e ~/.asdf/asdf.fish
    source ~/.asdf/asdf.fish
    if not test -e ~/.config/fish/completions/asdf.fish
        mkdir -p ~/.config/fish/completions; and ln -s ~/.asdf/completions/asdf.fish ~/.config/fish/completions
    end
end

if test -x (which fnox)
    export FNOX_DAEMON=on
    fnox activate fish | source
end

if test -x (which mise)
    mise activate fish | source
end
