ardour {
	["type"]    = "EditorAction",
	name        = "Rig inputs",
	license     = "MIT",
	author      = "theHarmonicAlgorithm",
	description = [[Builds the synth rig in the open session: one stereo audio track per standalone app, each taking its pair of the Rig Inputs aggregate device and monitoring it live; two MIDI tracks on the IAC bus, Drums playing the SoniX DRUMFLX plugin on channel 10 and Guitar playing Surge XT on channel 4; and Tritik Visu on the master. Safe to run again: existing tracks are kept and their inputs refreshed, and Visu is added once.]]
}

function factory () return function ()

	-- Each standalone app plays into its own Rig virtual device; the Rig Inputs aggregate
	-- lays them out as consecutive input pairs, in this order. Its first channel is the
	-- track's left input. Inputs 7-8 (Rig 909) are spare.
	local tracks = {
		{ "Model D",   1 },
		{ "Model 15",  3 },
		{ "Animoog",   5 },   -- Animoog Z, on the Rig FM device
		{ "MPC",       9 },
	}
	-- An earlier layout named the Animoog's pair after the synth it replaced.
	local renamed = { ["FM"] = "Animoog" }

	-- Two voices are plugins, so they take MIDI rather than audio: each hears its own
	-- channel of the IAC bus through Channel Pass. A fader is set once, when the track
	-- is made.
	local voices = {
		{ name = "Drums",  plug = "aumu-DrFx-SnXA", called = "DRUMFLX",     -- Sonix Audio: the twelve pads' notes only
		  chan = 10, lo = 48, hi = 59 },
		{ name = "Guitar", plug = "aumu-SgXT-VmbA", called = "Surge XT",    -- the lead guitar's line, on a synth
		  chan = 4,  lo = 0,  hi = 127, fader = -12 },
	}
	local ANALYSER   = "aufx-Visu-TrTk"   -- Tritik: Visu

	local function say (...) print ("rig inputs:", ...) end

	local engine = Session:engine ()
	local function physical (kind)
		local _, t = engine:get_backend_ports ("", ARDOUR.DataType (kind),
			ARDOUR.PortFlags.IsOutput | ARDOUR.PortFlags.IsPhysical, C.StringVector ())
		local names = {}
		for name in t[4]:iter () do names[#names + 1] = name end
		return names
	end

	-- the engine's capture ports in channel order (the engine calls them outputs)
	local capture = physical ("audio")
	table.sort (capture, function (a, b)
		return (tonumber (a:match ("(%d+)$")) or 0) < (tonumber (b:match ("(%d+)$")) or 0)
	end)
	if #capture < 10 then
		say ("the input device has " .. #capture .. " channels, not Rig Inputs' 10 - choose Rig Inputs as the input device in Window > Audio/MIDI Setup, then run this again")
		return
	end

	for old, new in pairs (renamed) do
		local r = Session:route_by_name (old)
		if not r:isnil () and Session:route_by_name (new):isnil () then r:set_name (new) end
	end

	local made, kept = 0, 0
	for _, row in ipairs (tracks) do
		local name, first = row[1], row[2]
		local track = Session:route_by_name (name)
		if track:isnil () then
			local list = Session:new_audio_track (2, 2, ARDOUR.RouteGroup (), 1, name,
				ARDOUR.PresentationInfo.max_order, ARDOUR.TrackMode.Normal, false)
			track = list:front ()
			made = made + 1
		else
			kept = kept + 1
		end
		for side = 0, 1 do
			local port = track:input ():audio (side)
			local source = capture[first + side]
			local ok = pcall (function () port:disconnect_all (); port:connect (source) end)
			if not ok then say ("could not connect " .. name .. " to " .. source) end
		end
		-- A jam plays through without record-arming: the track always passes its input.
		track:to_track ():monitoring_control ():set_value (ARDOUR.MonitorChoice.MonitorInput,
			PBD.GroupControlDisposition.NoGroup)
	end

	local function processor_named (route, text)
		local i = 0
		while true do
			local p = route:nth_processor (i)
			if p:isnil () then return nil end
			if p:display_name ():find (text) then return p end
			i = i + 1
		end
	end

	local iac
	for _, name in ipairs (physical ("midi")) do
		local pretty = engine:get_pretty_name_by_name (name)
		if (pretty and pretty:find ("IAC")) or name:find ("IAC") then iac = name; break end
	end

	-- the plugin voices
	local said = {}
	for _, v in ipairs (voices) do
		local state = "kept"
		local t = Session:route_by_name (v.name)
		if t:isnil () then
			local info = ARDOUR.LuaAPI.new_plugin_info (v.plug, ARDOUR.PluginType.AudioUnit)
			if info:isnil () then
				state = "NOT made - scan for new plugins in Window > Plugin Manager so " .. v.called .. " is listed, then run this again"
			else
				local list = Session:new_midi_track (
					ARDOUR.ChanCount (ARDOUR.DataType ("midi"), 1),
					ARDOUR.ChanCount (ARDOUR.DataType ("audio"), 2),
					true, info, nil, ARDOUR.RouteGroup (), 1, v.name,
					ARDOUR.PresentationInfo.max_order, ARDOUR.TrackMode.Normal, false, false)
				t = list:front ()
				local filter = ARDOUR.LuaAPI.new_luaproc (Session, "Channel Pass")
				if filter:isnil () then
					state = "made, but Channel Pass is missing - link it into the scripts folder and restart Mixbus"
				else
					t:add_processor_by_index (filter, 0, nil, true)
					state = "made"
				end
				if v.fader then
					t:gain_control ():set_value (ARDOUR.DSP.dB_to_coefficient (v.fader), PBD.GroupControlDisposition.NoGroup)
				end
				made = made + 1
			end
		end
		if not t:isnil () then
			local filter = processor_named (t, "Channel Pass")
			if filter then
				ARDOUR.LuaAPI.set_processor_param (filter, 0, v.chan)
				ARDOUR.LuaAPI.set_processor_param (filter, 1, v.lo)
				ARDOUR.LuaAPI.set_processor_param (filter, 2, v.hi)
				ARDOUR.LuaAPI.set_processor_param (filter, 3, 0)
			end
			if iac then
				local port = t:input ():midi (0)
				local ok = pcall (function () port:disconnect_all (); port:connect (iac) end)
				if not ok then say ("could not connect " .. v.name .. " to " .. iac) end
			else
				state = state .. ", but no IAC port was found - switch the IAC Driver online, then run this again"
			end
			-- like the audio tracks, it plays without record-arming
			t:to_track ():monitoring_control ():set_value (ARDOUR.MonitorChoice.MonitorInput,
				PBD.GroupControlDisposition.NoGroup)
		end
		said[#said + 1] = v.name .. " " .. state
	end

	local master = Session:master_out ()
	local visu = "already on the master"
	if not processor_named (master, "Visu") then
		local p = ARDOUR.LuaAPI.new_plugin (Session, ANALYSER, ARDOUR.PluginType.AudioUnit, "")
		if p:isnil () then
			visu = "NOT added - scan for new plugins in Window > Plugin Manager, then run this again"
		else
			master:add_processor_by_index (p, 0, nil, true)
			visu = "added to the master"
		end
	end

	say (made .. " tracks made, " .. kept .. " kept; inputs " .. capture[1] .. " onwards; " .. table.concat (said, "; ") .. "; Visu " .. visu)
end end
