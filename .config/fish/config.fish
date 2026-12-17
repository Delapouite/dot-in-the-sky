set -x EDITOR kak
set -x PAGER 'less --jump-target 5' # scrolloff
set -x VISUAL kak
# XDG user directories
set -x GOBIN "$HOME/.local/bin"
set -x GOPATH "$HOME/.local/share/go"
set -x FZF_DEFAULT_OPTS_FILE "$HOME/.config/fzf/config"
set -x NPM_CONFIG_USERCONFIG "$HOME/.config/npm/config"

alias zed='zeditor'
# plurals
alias builtins='builtin --names'

abbr --add --position anywhere -- ... '../../'
abbr --add --position anywhere -- .... '../../../'
abbr --add --position anywhere -- ..... '../../../../'
abbr --add --position anywhere -- ...... '../../../../../'

# curl
abbr --add --position anywhere -- --jwt '--header "Authorization: Bearer $JWT"'

# docker / podman
abbr --add --position anywhere -- --transient '--rm --interactive --tty'

# use fish_key_reader
bind alt-right kill-word
bind alt-shift-right kill-bigword
bind alt-left backward-kill-word
bind alt-shift-left backward-kill-bigword
bind ctrl-backspace backward-kill-bigword
bind ctrl-l accept-autosuggestion

fish_add_path ~/.local/bin

# prompt
if type -q starship
	function starship_transient_prompt_func
		starship module character
	end

	starship init fish | source
	enable_transience
end

if type -q direnv
	direnv hook fish | source
end

if type -q zoxide
	zoxide init fish | source
end

if test -e /opt/asdf-vm/asdf.fish
	# source /opt/asdf-vm/asdf.fish
end

if status is-interactive && type -q atuin
	atuin init fish | source
end

if type -q mise
	mise activate fish | source
end
