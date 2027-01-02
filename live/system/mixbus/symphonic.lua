ardour {
	["type"]    = "EditorAction",
	name        = "Symphonic rig",
	license     = "MIT",
	author      = "theHarmonicAlgorithm",
	description = [[Builds the Symphonic rig in the open session: one MIDI track per orchestral voice, each with a Channel Pass filter and a BBC Symphony Orchestra instance, fed from the IAC bus and sending to Mixbus 1, renamed Hall, for the room. Safe to run again: existing tracks are kept, their filter settings and input are refreshed, and an out-of-date filter is replaced. A new track's fader takes the rig's balance; faders already moved are only reset to it when asked.]]
}

function factory () return function ()

	local INSTRUMENT = "aumu-Sant-SpFi"   -- Spitfire Audio: BBC Symphony Orchestra
	local HALL       = "Hall"

	-- how many settings the current Channel Pass has
	local FILTER_PARAMS = 5

	-- name, MIDI channel, lowest note, highest note, velocity to CC1, transpose,
	-- fader in dB.
	--
	-- The faders are the balance. The sampler's own is a full orchestra's, the
	-- strings well over single winds; these put each voice where the NanoSynth's
	-- mix has it, so a piece's marks mean on this rig what they mean there. They
	-- were measured on copies of the session, each track at the notes the pieces
	-- play on it, with the sampler's own expression and gain at rest (setupRig
	-- puts them there). The timpani set the ceiling: one stroke at full velocity
	-- peaks 3 dB under full scale on the master.
	--
	-- Tracks sharing a channel are separated by note range: the trombones, the
	-- four pizzicato sections, and the kit with the bells.
	--
	-- No range starts below 12: the sampler reads keys 0-3 as keyswitches
	-- (long, spiccato, pizzicato, tremolo), and a stray low note would change
	-- a track's technique.
	--
	-- The sampler's sustained techniques ignore velocity and take their
	-- loudness from CC1, so those tracks have the filter send each note's
	-- velocity as CC1 ahead of it. Struck and plucked sounds follow velocity.
	--
	-- The pizzicato channel carries every section's plucked notes with nothing
	-- to say whose they are, so register decides. The sections' pizzicato
	-- overlaps from E2 to B4, and the splits sit where each section's own notes
	-- mostly lie across the Andante, the Arabesque and the orchestra surface,
	-- but for one: the celli keep the notes up to G#3, because the violas'
	-- plucked notes below A3 are some ten dB weaker than the rest of their
	-- register.
	--
	-- Two instruments' keys are not their pitches:
	--   the timpani sound an octave below their keys (48-74 play C2-D4), so
	--   the track takes the notes as written, 36-62, and moves them up twelve;
	--   the bells sound on keys 61-79, inside the kit's 48-74 on the same
	--   channel, so they are played an octave up, 75-91, and moved down.
	-- Channel 10 below 48 is the MPC's lane and above 107 the harmonic-state
	-- notes; neither range includes them.
	local tracks = {
		{ "Flutes",          1,  12, 127, true,    0,  -18.9 },
		{ "Oboes",           2,  12, 127, true,    0,  -22.1 },
		{ "Clarinets",       3,  12, 127, true,    0,  -13.7 },
		{ "Bassoons",        4,  12, 127, true,    0,  -15.7 },
		{ "Horns",           5,  12, 127, true,    0,  -25.9 },
		{ "Tenor Trombones", 6,  48, 127, true,    0,  -27.0 },
		{ "Bass Trombones",  6,  12,  47, true,    0,  -16.0 },
		{ "Piano",           7,  12, 127, false,   0,  -24.6 },
		{ "Timpani",         8,  36,  62, false,  12,   -1.8 },
		{ "Basses",          9,  12, 127, true,    0,  -28.8 },
		{ "Percussion",     10,  48,  74, false,   0,   -8.1 },
		{ "Tubular Bells",  10,  75,  91, false, -12,   -8.1 },
		{ "Harp",           11,  12, 127, false,   0,  -19.5 },
		{ "Pizz Basses",    12,  12,  44, false,   0,  -15.3 },
		{ "Pizz Celli",     12,  45,  56, false,   0,  -14.4 },
		{ "Pizz Violas",    12,  57,  71, false,   0,  -12.8 },
		{ "Pizz Violins",   12,  72, 127, false,   0,  -15.9 },
		{ "Violins 1",      13,  12, 127, true,    0,  -25.5 },
		{ "Violins 2",      14,  12, 127, true,    0,  -22.3 },
		{ "Celli",          15,  12, 127, true,    0,  -29.9 },
		{ "Violas",         16,  12, 127, true,    0,  -13.3 },
	}

	local function say (...) print ("symphonic:", ...) end

	-- the IAC bus, as the engine names it
	local function iac_port ()
		local engine = Session:engine ()
		local _, t = engine:get_backend_ports ("", ARDOUR.DataType ("midi"),
			ARDOUR.PortFlags.IsOutput | ARDOUR.PortFlags.IsPhysical, C.StringVector ())
		for name in t[4]:iter () do
			local pretty = engine:get_pretty_name_by_name (name)
			if (pretty and pretty:find ("IAC")) or name:find ("IAC") then return name end
		end
		return nil
	end

	local function processor_named (route, name)
		local i = 0
		while true do
			local p = route:nth_processor (i)
			if p:isnil () then return nil end
			if p:display_name () == name then return p end
			i = i + 1
		end
	end

	local info = ARDOUR.LuaAPI.new_plugin_info (INSTRUMENT, ARDOUR.PluginType.AudioUnit)
	if info:isnil () then
		say ("BBC Symphony Orchestra (AudioUnit) is not in Mixbus's plugin list - nothing built")
		return
	end

	-- the room: Mixbus 1 carries the reverb, fully wet
	local hall = Session:route_by_name (HALL)
	if hall:isnil () then
		hall = Session:route_by_name ("Mixbus 1")
		if not hall:isnil () then hall:set_name (HALL) end
	end

	local iac = iac_port ()
	if not iac then say ("no IAC port found - switch the IAC Driver online, then run this again") end

	local function dB (fader) return ARDOUR.DSP.accurate_coefficient_to_dB (fader:get_value ()) end
	local function set_dB (fader, level)
		fader:set_value (ARDOUR.DSP.dB_to_coefficient (level), PBD.GroupControlDisposition.NoGroup)
	end

	local made, kept, renewed = 0, 0, 0
	local standing = {}   -- the faders of tracks that were already here, with their levels
	for _, row in ipairs (tracks) do
		local name, chan, lo, hi, cc1, shift, level = row[1], row[2], row[3], row[4], row[5], row[6], row[7]
		local t = Session:route_by_name (name)
		if t:isnil () then
			local list = Session:new_midi_track (
				ARDOUR.ChanCount (ARDOUR.DataType ("midi"), 1),
				ARDOUR.ChanCount (ARDOUR.DataType ("audio"), 2),
				true, info, nil, ARDOUR.RouteGroup (), 1, name,
				ARDOUR.PresentationInfo.max_order, ARDOUR.TrackMode.Normal, false, false)
			t = list:front ()
			local filter = ARDOUR.LuaAPI.new_luaproc (Session, "Channel Pass")
			if filter:isnil () then
				say ("Channel Pass is not installed - restart Mixbus after linking it into the scripts folder")
				return
			end
			t:add_processor_by_index (filter, 0, nil, true)
			-- the send to the hall, at unity: its level is this voice's share of the room
			t:send_enable_controllable (0):set_value (1, PBD.GroupControlDisposition.NoGroup)
			set_dB (t:gain_control (), level)
			made = made + 1
		else
			standing[#standing + 1] = { t:gain_control (), level }
			kept = kept + 1
		end

		-- A session keeps its own copy of a plugin script, so a filter made
		-- before the script gained a setting has to be replaced to have it.
		local filter = processor_named (t, "Channel Pass")
		if filter and filter:to_insert ():plugin (0):parameter_count () < FILTER_PARAMS then
			local fresh = ARDOUR.LuaAPI.new_luaproc (Session, "Channel Pass")
			if fresh:isnil () or fresh:to_insert ():plugin (0):parameter_count () < FILTER_PARAMS then
				say ("Mixbus still has the old Channel Pass - quit Mixbus, reopen the session and run this again")
				return
			end
			t:remove_processor (filter, nil, true)
			t:add_processor_by_index (fresh, 0, nil, true)
			filter = fresh
			renewed = renewed + 1
		end
		if filter then
			ARDOUR.LuaAPI.set_processor_param (filter, 0, chan)
			ARDOUR.LuaAPI.set_processor_param (filter, 1, lo)
			ARDOUR.LuaAPI.set_processor_param (filter, 2, hi)
			ARDOUR.LuaAPI.set_processor_param (filter, 3, cc1 and 1 or 0)
			ARDOUR.LuaAPI.set_processor_param (filter, 4, shift)
		end

		if iac then
			local port = t:input ():midi (0)
			local ok = pcall (function () port:disconnect_all (); port:connect (iac) end)
			if not ok then say ("could not connect " .. name .. " to " .. iac .. " - connect it in the MIDI connections window") end
		end
	end

	-- The faders of tracks that were already here. All at one level, they are
	-- no one's balance and take the rig's. Otherwise they are a balance someone
	-- made, and it is only replaced on a yes.
	local flat, off = true, 0
	for _, f in ipairs (standing) do
		if math.abs (dB (f[1]) - dB (standing[1][1])) > 0.05 then flat = false end
		if math.abs (dB (f[1]) - f[2]) > 0.05 then off = off + 1 end
	end
	local balance = "as they were"
	if off > 0 then
		local yes = flat
		if not yes and LuaDialog then
			local ok, answer = pcall (function ()
				return LuaDialog.Message ("Symphonic rig",
					off .. " faders are not at the rig's balance. Set every fader to it?\n\nNo keeps them as they are.",
					LuaDialog.MessageType.Question, LuaDialog.ButtonType.Yes_No):run ()
			end)
			yes = ok and answer == LuaDialog.Response.Yes
		end
		if yes then
			for _, f in ipairs (standing) do set_dB (f[1], f[2]) end
			balance = "set to the rig's balance"
		end
	end

	say (made .. " tracks made, " .. kept .. " kept, " .. renewed .. " filters renewed, faders " .. balance
		.. (iac and (", input " .. iac) or ", NOT connected to IAC"))
end end
