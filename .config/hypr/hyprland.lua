-- Monitors
hl.monitor({
	output = "eDP-1",
	mode = "highres",
	position = "200x1080",
	scale = "1.333"
})
hl.monitor({
	output = "HDMI-A-1",
	mode = "preferred",
	position = "0x0",
	scale = "1"
})
hl.monitor({
	output = "DP-2",
	mode = "preferred",
	position = "1441x0",
	-- scale = "1.67"
})
hl.monitor({
	output = "",
	mode = "preferred",
	position = "0x0",
	scale = "1"
})

-- XWayland
hl.config({ xwayland = { force_zero_scaling = true } })

-- Environment
hl.env("XCURSOR_SIZE", "20")
-- qutebrowser crisp fonts
-- see https://www.reddit.com/r/qutebrowser/comments/15xmvaz/comment/kj941kr/
hl.env("QT_SCALE_FACTOR_ROUNDING_POLICY", "RoundPreferFloor")

-- Input
hl.config({
	input = {
		repeat_rate = 60,
		repeat_delay = 500,
		kb_layout = "us,us",
		kb_variant = "dvorak,",
		kb_model = "",
		kb_options = "grp:alts_toggle",
		kb_rules = "",
		resolve_binds_by_sym = true,
		follow_mouse = 1,
		sensitivity = 0.0,
		touchpad = {
			disable_while_typing = true,
			natural_scroll = false,
			drag_3fg = 1
		},
		touchdevice = {
			transform = 0,
			output = "eDP-1"
		},
		tablet = {
			output = "eDP-1"
		}
	}
})

-- General
hl.config({
	general = {
		gaps_in = 0,
		gaps_out = 0,
		border_size = 0,
		["col.active_border"] = "rgba(33ccffee)", "rgba(00ff99ee)", "45deg",
		["col.inactive_border"] = "rgba(595959aa)",
		layout = "dwindle"
	},
	decoration = {
		rounding = 10
	}
})

-- Decoration
hl.config({
	decoration = {
		rounding = 5,
		blur = {
			enabled = true,
			size = 3,
			passes = 1
		},
		shadow = {
			enabled = true
		}
	}
})

-- Animations
hl.config({
	animations = {
		enabled = false,
		bezier = {
			"smallbounce, 0.05, 0.9, 0.1, 1.05",
			"simple, 0.1,0.95,1,1.11",
			"overshoot, 0.05, 0.95, 0, 1.20",
			"testB, 0.62,0.35,0,1.85"
		},
		animation = {
			"windows, 1, 1, overshoot",
			"windowsOut, 1, 7, default, popin 80%",
			"border, 1, 10, default",
			"borderangle, 1, 8, default, once",
			"fade, 1, 3, default",
			"workspaces, 1, 1, default, slide"
		}
	}
})

-- Dwindle
hl.config({ dwindle = { preserve_split = true } })

-- Master
hl.config({ master = { new_status = "master" } })

-- Gesture
hl.gesture({fingers = 4, direction="horizontal", action = "workspace" })

-- Misc
hl.config({ misc = { focus_on_activate = true } })

-- Devices
hl.device({
	name = "epic-mouse-v1",
	sensitivity = -0.5
})
hl.device({
	name = "elan067d:00-04f3:3209-touchpad",
	sensitivity = 0.3
})
hl.device({
	name = "compx-2.4g-receiver-mouse",
	accel_profile = "flat",
	sensitivity = -0.1,
	scroll_method = "on_button_down",
    scroll_button = 276,
    scroll_button_lock = false,
	scroll_factor = 0.6
})

-- Window Rules
local center_w = "(monitor_w / 2) - (window_w / 2)"
local center_h = "(monitor_h / 2) - (window_h / 2)"
hl.window_rule({
	match = {
		class = "emacs"
	},
	workspace = 2
})
hl.window_rule({
	match = { class = "emacs" },
	no_initial_focus = true
})
hl.window_rule({
	match = { title = "org-capture-pop-frame" },
	workspace = "unset",
	float = true,
	center = true
})
hl.window_rule({
	match = { title = "dashboard-otps" },
	workspace = "unset",
	float = true,
	move = { center_w, center_h}
})
hl.window_rule({
	match = { initial_title = "emacs-everywhere" },
	workspace = "unset",
	float = true,
	move = { center_w, center_h }
})
hl.window_rule({
	match = { title = "satty" },
	float = true,
	size = { "monitor_w * 0.8", "monitor_h * 0.8"}
})

-- PIP Window Rules
hl.window_rule({
	match = { title = "Picture-in-Picture" },
	float = true,
	pin = true,
	size = { "monitor_w * 0.25", "monitor_h * 0.25"},
	move = { "monitor_w * 0.74", "monitor_h * 0.74"},
	keep_aspect_ratio = true
})

-- Keybinds
local mainMod = "SUPER"

hl.bind(mainMod .. "+ return", hl.dsp.exec_cmd("ghostty"))
hl.bind(mainMod .. "+ K", hl.dsp.window.close())
hl.bind(mainMod .. "+ SHIFT + Q", hl.dsp.exit())
hl.bind(mainMod .. "+ D", hl.dsp.exec_cmd("wayscriber -a"))
hl.bind(mainMod .. "+ B", hl.dsp.exec_cmd("thunar"))
hl.bind(mainMod .. "+ E", hl.dsp.exec_cmd([[emacsclient --eval "(emacs-everywhere)"]]))
hl.bind(mainMod .. "+ F", hl.dsp.window.float())
hl.bind(mainMod .. "+ M", hl.dsp.window.fullscreen({mode="maximized"}))
hl.bind(mainMod .. "+ SHIFT + M", hl.dsp.window.fullscreen({mode="fullscreen"}))
hl.bind(mainMod .. "+ P", hl.dsp.exec_cmd("~/.config/hypr/passmenu"))
hl.bind(mainMod .. "+ U", hl.dsp.exec_cmd("~/.config/hypr/passmenu user"))
hl.bind(mainMod .. "+ O", hl.dsp.exec_cmd("~/.config/hypr/passmenu otp"))
hl.bind(mainMod .. "+ SHIFT + P", hl.dsp.exec_cmd("~/.config/hypr/passmenu copy"))
hl.bind(mainMod .. "+ SHIFT + U", hl.dsp.exec_cmd("~/.config/hypr/passmenu user copy"))
hl.bind(mainMod .. "+ SHIFT + O", hl.dsp.exec_cmd("~/.config/hypr/passmenu otp copy"))
hl.bind(mainMod .. "+ CTRL + O", hl.dsp.exec_cmd("emacsclient --eval '(ra/get-dashboard-otps)'"))
hl.bind(mainMod .. "+ Q", hl.dsp.exec_cmd("hyprlock"))
-- rarely used
-- hl.bind(mainMod .. "+ S", "pin")
hl.bind(mainMod .. "+ J", hl.dsp.layout("togglesplit"))
hl.bind(mainMod .. "+ V", hl.dsp.exec_cmd([[cliphist list | fuzzel --width 80 --prompt " : " --dmenu | cliphist decode | wl-copy]]))
hl.bind(mainMod .. "+ W", hl.dsp.exec_cmd("networkmanager_dmenu"))
hl.bind(mainMod .. "+ SHIFT + T", hl.dsp.exec_cmd("~/.config/hypr/togglegaps"))
hl.bind(mainMod .. "+ SHIFT + V", hl.dsp.exec_cmd([[cliphist list | fuzzel --width 80  --prompt "󰆏 : " --dmenu | cliphist decode | xargs -0 wtype]]))
hl.bind(mainMod .. "+ L", hl.dsp.exec_cmd("~/.config/hypr/linkmark-org-protocol"))
hl.bind(mainMod .. "+ T", hl.dsp.exec_cmd([[xdg-open "org-protocol://capture?template=t"]]))

-- Runner
hl.bind(mainMod .. "+ space", hl.dsp.exec_cmd("fuzzel"))
hl.bind(mainMod .. "+ SHIFT + space", hl.dsp.exec_cmd("stest -flx $(echo $PATH | tr ':' ' ') | sort -u | fuzzel --dmenu | xargs -0 hyprctl dispatch exec --"))

-- Focus
hl.bind(mainMod .. "+ left", hl.dsp.focus({direction = "left"}))
hl.bind(mainMod .. "+ right", hl.dsp.focus({direction = "right"}))
hl.bind(mainMod .. "+ up", hl.dsp.focus({direction = "up"}))
hl.bind(mainMod .. "+ down", hl.dsp.focus({direction = "down"}))
hl.bind(mainMod .. "+ TAB", hl.dsp.window.cycle_next())

-- Monitor focus
hl.bind(mainMod .. "+ CTRL + TAB", hl.dsp.focus({monitor="+1"}))

-- Switch workspaces
for i = 1, 10 do
	local key = i % 10
	hl.bind(mainMod .. "+" .. key, hl.dsp.focus({workspace = i}))
	hl.bind(mainMod .. "+ SHIFT +" .. key, hl.dsp.window.move({workspace = i}))
end

-- Move workspace to other monitor
hl.bind(mainMod .. "+ SHIFT + TAB", hl.dsp.workspace.move({monitor = "+1"}))

-- Scroll through workspaces
hl.bind(mainMod .. "+ mouse_down", hl.dsp.focus({ workspace = "e+1" }))
hl.bind(mainMod .. "+ mouse_up", hl.dsp.focus({ workspace = "e-1" }))

-- Move/resize windows with mouse
hl.bind(mainMod .. "+ mouse:272", hl.dsp.window.drag(), { mouse = true, drag = true})
hl.bind(mainMod .. "+ mouse:272", hl.dsp.window.float(), { mouse = true, click = true})
hl.bind(mainMod .. "+ mouse:273", hl.dsp.window.resize(), { mouse = true })

hl.bind(mainMod .. "+ END", hl.dsp.exec_cmd("pidof hyprlock || hyprlock"))

-- Screenshot submap
hl.bind(mainMod .. "+ PRINT", hl.dsp.exec_cmd("hyprshot --raw - --mode region | satty -f -"))

-- put in super+print for now since there's bug
hl.bind("PRINT", hl.dsp.submap("prtscr"))

hl.define_submap("prtscr", "reset", function()
	-- https://github.com/hyprwm/Hyprland/discussions/14211
	-- disable for now because of bug
										-- hl.bind("PRINT", hl.dsp.exec_cmd("hyprshot --freeze --raw - --mode region | satty -f -"))
										hl.bind("w", hl.dsp.exec_cmd("hyprshot --freeze --raw - --mode window | satty -f -"))
										hl.bind("a", hl.dsp.exec_cmd("grim - | satty -f -"))
										hl.bind("m", hl.dsp.exec_cmd("hyprshot --freeze --raw - --mode output | satty -f -"))
										hl.bind("q", hl.dsp.exec_cmd("hyprshot --raw - --mode region | zbarimg PNG:- | cut -d: -f2- | head -c-1 | wl-copy"))
										hl.bind("t", hl.dsp.exec_cmd("hyprshot --freeze --raw - --mode region | tesseract stdin stdout | wl-copy"))
										hl.bind("v", hl.dsp.exec_cmd("~/.config/hypr/wf-record"))
										hl.bind("c", hl.dsp.exec_cmd("hyprpicker | wl-copy"))
										hl.bind("escape", hl.dsp.submap("reset"))
										hl.bind("catchall", hl.dsp.submap("reset"))
end)

function wtype(mod, keys)
	return " -M " .. mod .. " " .. keys .. " -m " .. mod .. " "
end

-- Inserts submap
hl.bind(mainMod .. "+ i", hl.dsp.submap("inserts"))
hl.define_submap("inserts", "reset",
				 function()
					 hl.bind("d", hl.dsp.exec_cmd("wtype $(date '+%Y%m%d')"))
					 hl.bind("t", hl.dsp.exec_cmd("wtype $(date '+%Y%m%d-%H%M%S')"))
					 hl.bind("e", hl.dsp.exec_cmd(
						 "wtype ricky.anderson+@xendit.co && wtype " ..
							 wtype("ctrl", "-k Left") .. wtype("ctrl", "-k Left") .. "-k Left"
					 ))
					 hl.bind("escape", hl.dsp.submap("reset"))
					 hl.bind("catchall", hl.dsp.submap("reset"))
				 end)

-- fn keys
hl.bind("XF86AudioMute", hl.dsp.exec_cmd("~/.config/hypr/volume-popup mute"), {locked = true, submap_universal = true})
hl.bind("XF86AudioMicMute", hl.dsp.exec_cmd("pactl set-source-mute @DEFAULT_SOURCE@ toggle"), {locked = true, submap_universal = true})
hl.bind("XF86AudioLowerVolume", hl.dsp.exec_cmd("~/.config/hypr/volume-popup down"), {locked = true, repeating = true, submap_universal = true})
hl.bind("XF86AudioRaiseVolume", hl.dsp.exec_cmd("~/.config/hypr/volume-popup up"),{locked = true, repeating = true, submap_universal = true})
hl.bind("XF86MonBrightnessUp", hl.dsp.exec_cmd("brightnessctl set +1%"),{locked = true, repeating = true, submap_universal = true})
hl.bind("XF86MonBrightnessDown", hl.dsp.exec_cmd("brightnessctl -n 1 set 1%-"),{locked = true, repeating = true, submap_universal = true})
hl.bind("XF86AudioPlay", hl.dsp.exec_cmd("playerctl play"),{locked = true, submap_universal = true})
hl.bind("XF86AudioPause", hl.dsp.exec_cmd("playerctl pause"),{locked = true, submap_universal = true})
hl.bind("XF86AudioNext", hl.dsp.exec_cmd("playerctl next"),{locked = true, submap_universal = true})
hl.bind("XF86AudioPrev", hl.dsp.exec_cmd("playerctl previous"),{locked = true, submap_universal = true})

-- hl.bind("F3", hl.dsp.exec_cmd("wtype -M win -k k -s 500 -m win -M ctrl -M shift -k p -m shift -s 800 -k v -m ctrl -s 100 -k return -s 100 -k F12"))
-- hl.bind("F2", hl.dsp.exec_cmd("wtype -M ctrl -k t -k v -m ctrl -s 50 -k return"))

-- Plugin: hyprfocus
-- hl.config({
-- 	plugin = {
-- 		hyprfocus = {
-- 			enabled = true,
-- 			animate_floating = false,
-- 			animate_workspacechange = false,
-- 			focus_animation = "flash",
-- 			flash = {
-- 				flash_opacity = 0.7,
-- 				in_bezier = "bezIn",
-- 				in_speed = 0.5,
-- 				out_bezier = "bezOut",
-- 				out_speed = 3
-- 			},
-- 			shrink = {
-- 				shrink_percentage = 0.99,
-- 				in_bezier = "easeInOutBack",
-- 				in_speed = 1.5,
-- 				out_bezier = "easeInOutBack",
-- 				out_speed = 3
-- 			}
-- 		}
-- 	}
-- })

-- Plugin beziers
-- hl.config({
-- 	animations = {
-- 		bezier = {
-- 			"bezIn, 0.5, 0.0, 1.0, 0.5",
-- 			"bezOut, 0.0, 0.5, 0.5, 1.0",
-- 			"overshot, 0.05, 0.9, 0.1, 1.05",
-- 			"smoothOut, 0.36, 0, 0.66, -0.56",
-- 			"smoothIn, 0.25, 1, 0.5, 1",
-- 			"realsmooth, 0.28, 0.29, 0.69, 1.08",
-- 			"easeInOutBack, 0.68, -0.6, 0.32, 1.6"
-- 		}
-- 	}
-- })

-- Autostart
hl.on("hyprland.start",
	  function()
		  hl.exec_cmd("wl-paste --type text --watch cliphist store")
		  hl.exec_cmd("wl-paste --type image --watch cliphist store")
		  hl.exec_cmd("waybar")
		  hl.exec_cmd("iio-hyprland")
		  hl.exec_cmd("hypridle")
		  hl.exec_cmd("/usr/libexec/hyprpolkitagent")
end)

