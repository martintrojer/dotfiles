-- Rex key bindings. Everything else stays Rex's defaults; see rex/README.md.
-- luacheck: read globals rex

-- Ctrl+h/j/k/l move between panes, vim-tmux-navigator style. When the focused
-- pane runs nvim, debrief, ramble (or tmux, which has its own navigator) the
-- key is forwarded to the pane, and it hands focus back with `rex focus DIR`
-- at its edge. Defined as a rex.action (not a Lua function binding, which
-- compiles to client.key.forward and runs on the remote host's init.lua) so
-- it works on every remote Linux host without deploying init.lua there.
local terminal = "com.superlogical.terminal"
local passthrough = { nvim = true, vim = true, tmux = true, debrief = true, ramble = true }

rex.action({
	name = "navigate_pane",
	title = "Focus Pane (Vim-Aware)",
	description = "Move focus between panes, or send the key to nvim/vim/tmux/debrief/ramble.",
	keywords = "focus pane navigate vim tmux direction",
	args = { direction = "string", key = "string" },
	run = function(ctx, args)
		local p = rex.block.call(terminal, "process", { block_id = ctx.block_id })
		local fg = p and p.foreground and p.foreground.name
		if fg and passthrough[fg] then
			rex.client.queue("pane.send_key", { key = args.key })
			return
		end
		rex.session.focus_direction({ direction = args.direction })
	end,
})

rex.bind("ctrl+h", "navigate_pane", { direction = "left", key = "ctrl+h" })
rex.bind("ctrl+j", "navigate_pane", { direction = "down", key = "ctrl+j" })
rex.bind("ctrl+k", "navigate_pane", { direction = "up", key = "ctrl+k" })
rex.bind("ctrl+l", "navigate_pane", { direction = "right", key = "ctrl+l" })

-- The Rex server runs with launchd's PATH; tools like murmur, fzf, rex, and pi
-- live in ~/.local/bin, Nix profiles, Homebrew, or /usr/local/bin.
local home = os.getenv("HOME")
local path_dirs = {
	home .. "/.local/bin",
	home .. "/.nix-profile/bin",
	"/run/current-system/sw/bin",
	"/opt/homebrew/bin",
	"/usr/local/bin",
}
local full_path = table.concat(path_dirs, ":") .. ":/usr/bin:/bin:/usr/sbin:/sbin"

-- mu-crew leader (`cmd+b`, mirroring tmux `ctrl+b` while leaving `ctrl+b` free
-- for nested tmux): binds s (muster sessions), a (muster agents), G (murmur
-- dash), and T (rename from cwd). Lives in mu-crew/dotfiles (rex/mu-crew.lua),
-- cloned by dotfiles-sync at the pin in _dotfiles_sync/pins.py, like the
-- tmux/mu-crew.conf .tmux.conf sources. Fail-soft until that clone has rex/.
package.path = home .. "/.local/share/mu-crew-dotfiles/rex/?.lua;" .. package.path
local ok, crew = pcall(require, "mu-crew")
if ok then
	crew.setup({ key = false, path = path_dirs })
end

-- Leader + P (`cmd+b` then `P`): pi-restore fzf picker in an 80% floating
-- layer, matching vtmux's `prefix + P` and mu-crew's `mu_crew_leader`.
-- Checks --rows first so an empty list doesn't flash a layer.
local pi_restore = home .. "/.local/bin/pi-restore"
rex.action({
	name = "pi_restore",
	title = "Restore Pi Session…",
	description = "Open the pi-restore fzf picker in a floating layer.",
	keywords = "pi restore session star picker resume",
	run = function(ctx)
		if ctx.server then
			error("pi-restore is local only", 0)
		end
		local r, err = rex.exec({ pi_restore, "--rows" }, { env = { PATH = full_path }, timeout = 5 })
		if r == nil then
			error("pi-restore: " .. tostring(err), 0)
		end
		if not r.ok then
			error("pi-restore: " .. (r.stderr or ("exit " .. tostring(r.code))), 0)
		end
		if not r.stdout:match("%S") then
			return
		end
		local layer, lerr = rex.call("session.new_layer", {
			session_id = ctx.session_id,
			bounds = { 0.1, 0.1, 0.8, 0.8 },
			focus = true,
			layout = rex.layout.block({
				flavor = "com.superlogical.terminal.shell",
				label = "pi-restore",
				options = {
					command = { "/bin/sh", "-c", 'export PATH="$0"; exec "$1"', full_path, pi_restore },
				},
			}),
		})
		if type(layer) ~= "table" then
			error("pi-restore layer: " .. tostring(lerr), 0)
		end
	end,
})
-- Flip back and forth between the two most recently focused locations across
-- any tab, session, or host (`cmd+g`, and `cmd+b g` via mu_crew_leader).
-- Rex's `focus_history.reverse` is per-server, so it cannot cross hosts; Rex's
-- client-side `client.navigate.back`/`forward` crosses tabs, sessions, and
-- hosts, but behaves like browser history. Track a tiny per-client toggle so
-- repeating `cmd+g` flips between the last two locations instead of walking
-- further back.
local nav_state = {}

local function nav_loc(ctx)
	return (ctx.server or "") .. "\0" .. (ctx.session_id or "") .. "\0" .. (ctx.block_id or "")
end

rex.action({
	name = "last_visited",
	title = "Last Visited (Back-and-Forth)",
	description = "Flip back and forth between the last two focused locations across any tab, session, or host.",
	keywords = "last previous back forth toggle flip window tab session host navigate",
	run = function(ctx)
		local cid = ctx.client_id or "default"
		local cur = nav_loc(ctx)
		local st = nav_state[cid]

		if st and st.next == "forward" and cur ~= st.b and (st.a == nil or cur == st.a) then
			st.a = cur
			st.next = "back"
			rex.client.queue("client.navigate.forward")
			return
		end

		if st and st.next == "back" and cur == st.b then
			st.next = "forward"
			rex.client.queue("client.navigate.back")
			return
		end

		nav_state[cid] = { next = "forward", b = cur, a = nil }
		rex.client.queue("client.navigate.back")
	end,
})

rex.bind("cmd+g", "last_visited")

-- tmux-parity actions under `cmd+b` (`mu_crew_leader`):
--   g  last visited back-and-forth   (tmux prefix+g / sway mod+g / macOS Hyper+G)
--   l  last window in same session   (tmux prefix+l / sway mod+Shift+g)
--   r  cycle horizontal split width  (tmux prefix+r / sway mod+r / macOS Hyper+R)
--   R  reload Rex init.lua           (tmux prefix+R / sway mod+Shift+r)
--   z  toggle zoom on focused pane   (tmux prefix+z / sway mod+f)
rex.action({
	name = "last_session",
	title = "Last Session (Back-and-Forth)",
	description = "Switch to the previously focused session.",
	keywords = "last previous session back forth toggle",
	run = function(ctx)
		local res, err = rex.call("focus_history.reverse", { not_session_id = ctx.session_id })
		if type(res) ~= "table" then
			error("last_session: " .. tostring(err), 0)
		end
		if res.reversed and res.session_id then
			rex.client.queue("session.select", { session_id = res.session_id, window_id = res.window_id })
		end
	end,
})

rex.action({
	name = "last_window",
	title = "Last Window (Back-and-Forth)",
	description = "Switch to the previously focused window in this session.",
	keywords = "last previous window back forth toggle",
	run = function(ctx)
		local res, err = rex.call("focus_history.reverse", {
			session_id = ctx.session_id,
			not_window_id = ctx.window_id,
		})
		if type(res) ~= "table" then
			error("last_window: " .. tostring(err), 0)
		end
		if res.reversed and res.window_id then
			rex.client.queue("session.select", { session_id = res.session_id, window_id = res.window_id })
		end
	end,
})

local function first_leaf(node)
	if not node then
		return nil
	end
	if node.block_id then
		return node.block_id
	end
	if node.split then
		return first_leaf(node.split.before) or first_leaf(node.split.after)
	end
	return nil
end

local function find_horizontal_split(node, target_id)
	if not node then
		return false, nil, false
	end
	if node.block_id then
		return node.block_id == target_id, nil, false
	end
	local s = node.split
	if not s then
		return false, nil, false
	end
	local in_before, deep_split, deep_on_before = find_horizontal_split(s.before, target_id)
	if in_before then
		if deep_split then
			return true, deep_split, deep_on_before
		end
		if s.direction == "horizontal" then
			return true, s, true
		end
		return true, nil, false
	end
	local in_after, deep_split2, deep_on_before2 = find_horizontal_split(s.after, target_id)
	if in_after then
		if deep_split2 then
			return true, deep_split2, deep_on_before2
		end
		if s.direction == "horizontal" then
			return true, s, false
		end
		return true, nil, false
	end
	return false, nil, false
end

rex.action({
	name = "cycle_pane_width",
	title = "Cycle Pane Width (1/3 - 1/2 - 2/3)",
	description = "Cycle the focused pane's horizontal split width through 1/3, 1/2, and 2/3.",
	keywords = "resize width split cycle proportion",
	run = function(ctx)
		if not ctx.session_id or not ctx.block_id then
			return
		end
		local view, err = rex.call("session.view", { session_id = ctx.session_id })
		if type(view) ~= "table" or not view.windows then
			error("cycle_pane_width: " .. tostring(err), 0)
		end
		local win
		for _, w in ipairs(view.windows) do
			if w.window_id == ctx.window_id or (not ctx.window_id and w.window_id == view.active_window_id) then
				win = w
				break
			end
		end
		if not win or not win.layers then
			return
		end
		local split, on_before
		for _, layer in ipairs(win.layers) do
			local found, s, before = find_horizontal_split(layer.layout, ctx.block_id)
			if found then
				split, on_before = s, before
				break
			end
		end
		if not split then
			return
		end
		local before_id = on_before and ctx.block_id or first_leaf(split.before)
		local after_id = (not on_before) and ctx.block_id or first_leaf(split.after)
		if not before_id or not after_id then
			return
		end
		local frac = on_before and split.ratio or (1 - split.ratio)
		local next_frac
		if frac < 0.4 then
			next_frac = 0.5
		elseif frac < 0.6 then
			next_frac = 2 / 3
		else
			next_frac = 1 / 3
		end
		local next_ratio = on_before and next_frac or (1 - next_frac)
		local _, rerr = rex.call("session.resize_pane", {
			session_id = ctx.session_id,
			direction = "horizontal",
			before_block_id = before_id,
			after_block_id = after_id,
			ratio = next_ratio,
		})
		if rerr then
			error("cycle_pane_width: " .. tostring(rerr), 0)
		end
	end,
})

rex.action({
	name = "config_reload",
	title = "Reload Rex Config",
	description = "Reload ~/.config/rex/init.lua and refresh client keymaps.",
	keywords = "reload config init lua keymap",
	run = function()
		local res, err = rex.call("server.config_reload", {})
		if type(res) ~= "table" then
			error("config_reload: " .. tostring(err), 0)
		end
	end,
})

rex.action({
	name = "zoom_pane",
	title = "Zoom Pane",
	description = "Toggle zoom on the focused pane.",
	keywords = "zoom maximize pane fullscreen",
	run = function(ctx)
		local res, err = rex.call("session.zoom_block", {
			session_id = ctx.session_id,
			block_id = ctx.block_id,
		})
		if type(res) ~= "table" then
			error("zoom_pane: " .. tostring(err), 0)
		end
	end,
})

if ok then
	rex.bind("mu_crew_leader/shift+p", "pi_restore")
	rex.bind("mu_crew_leader/g", "last_visited")
	rex.bind("mu_crew_leader/l", "last_window")
	rex.bind("mu_crew_leader/r", "cycle_pane_width")
	rex.bind("mu_crew_leader/shift+r", "config_reload")
	rex.bind("mu_crew_leader/z", "zoom_pane")
end
