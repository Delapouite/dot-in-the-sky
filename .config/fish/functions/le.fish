function le --description 'print sorted and colorful environment variables'
	set --local hide 0

	if test -n "$argv[1]"
		set hide 1
	end

	set --local atuin 'ATUIN_SESSION|ATUIN_SHLVL|ATUIN_TMUX_POPUP'
	set --local direnv 'DIRENV_DIFF|DIRENV_DIR|DIRENV_FILE|DIRENV_WATCHES'
	set --local eza 'EZA_COLORS'
	set --local go 'GOBIN'
	set --local gtk 'GTK_MODULES'
	set --local js 'PNPM_HOME'
	set --local kitty 'KITTY_INSTALLATION_DIR|KITTY_PID|KITTY_PUBLIC_KEY|KITTY_WINDOW_ID'
	set --local mise '__MISE_DIFF|__MISE_ORIG_PATH|__MISE_SESSION|MISE_SHELL'
	set --local ssh 'SSH_AGENT_PID|SSH_AUTH_SOCK'
	set --local starship 'STARSHIP_SESSION_KEY|STARSHIP_SHELL'
	set --local systemd 'DBUS_SESSION_BUS_ADDRESS|INVOCATION_ID|MEMORY_PRESSURE_WATCH|MEMORY_PRESSURE_WRITE|SYSTEMD_EXEC_PID'
	set --local term 'COLORTERM|TERM|TERMINFO'
	set --local tool 'ASDF_DIR|FZF_DEFAULT_OPTS|FZF_DEFAULT_OPTS_FILE|I3SOCK|NPM_CONFIG_USERCONFIG'
	set --local vapoursynth 'VSSCRIPT_PATH'
	set --local wellknown 'EDITOR|HOME|LANG|LOGNAME|MAIL|MANPATH|MOTD_SHOWN|PAGER|PATH|PWD|SHELL|SHLVL|USER|VISUAL'
	set --local xdg 'DESKTOP_STARTUP_ID|XDG_RUNTIME_DIR|XDG_SEAT|XDG_SESSION_CLASS|XDG_SESSION_ID|XDG_SESSION_TYPE|XDG_VTNR'
	set --local xorg 'DISPLAY|WINDOWID|WINDOWPATH|XAUTHORITY'
	set --local masked "$atuin|$direnv|$eza|$go|$gtk|$js|$kitty|$mise|$ssh|$starship|$systemd|$term|$tool|$vapoursynth|$wellknown|$xdg|$xorg"

	env -0 | sort -z | tr '\0' '\n' | awk "\
	match(\$0, /^($masked)=(.*)/, m) { \
		if ($hide == 0) { \
			masked++; \
			printf \"\x1b[38;2;98;114;164m%s\x1b[m \x1b[38;2;173;178;203m%s\x1b[m\n\", m[1], m[2]; \
		} \
		next; \
	} \
	match(\$0, /([^=]*)=(.*)/, m) { \
		specific++; \
		printf \"\x1b[36m%s\x1b[m %s\n\", m[1], m[2]; \
	} \
	END { \
		printf \"masked: %d, specific: %d, total: %d\n\", masked, specific, masked + specific; \
	}"
end

