# Read by ~/.local/bin/phimacs so every call asks systemd, not a stray process.
export PHIMACS_STATE_DIR="$HOME/.local/state/phimacs"
export PHIMACS_PI="$HOME/.local/share/mise/installs/npm-earendil-works-pi-coding-agent/1.8.0/node_modules/@earendil-works/pi-coding-agent/dist/bundle/cli.js"
export PHIMACS_PIMUX_SUPERVISOR_COMMAND=systemctl
export PHIMACS_PIMUX_SUPERVISOR_ARGS='["--user","start","phimacs-pimux.service"]'
export PHIMACS_PIMUX_SUPERVISOR_STOP_ARGS='["--user","stop","phimacs-pimux.service"]'
