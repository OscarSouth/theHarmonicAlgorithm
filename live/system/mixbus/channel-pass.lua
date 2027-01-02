ardour {
	["type"]    = "dsp",
	name        = "Channel Pass",
	category    = "Utility",
	license     = "MIT",
	author      = "theHarmonicAlgorithm",
	description = [[Pass one MIDI channel and, within it, one note range; drop everything else. Sixteen channels arrive on one port, so one of these in front of each instrument gives every track its own channel, and lets several tracks share a channel by range. With "Velocity to CC1" on, each note-on is preceded by its velocity as CC1, for instruments whose loudness follows CC1. "Transpose" moves the notes that pass, for an instrument whose keys are not its pitches.]]
}

function dsp_ioconfig ()
	return { { midi_in = 1, midi_out = 1, audio_in = 0, audio_out = 0 }, }
end

function dsp_params ()
	return {
		{ ["type"] = "input", name = "Channel",          min = 1, max = 16,  default = 1,   integer = true },
		{ ["type"] = "input", name = "Lowest note",      min = 0, max = 127, default = 0,   integer = true },
		{ ["type"] = "input", name = "Highest note",     min = 0, max = 127, default = 127, integer = true },
		{ ["type"] = "input", name = "Velocity to CC1",  min = 0, max = 1,   default = 0,   toggled = true },
		{ ["type"] = "input", name = "Transpose",        min = -48, max = 48, default = 0,  integer = true, unit = "st" },
	}
end

function dsp_run (_, _, n_samples)
	assert (type (midiin) == "table")
	assert (type (midiout) == "table")
	local ctrl = CtrlPorts:array ()
	local chan = math.floor (ctrl[1] + 0.5) - 1
	local lo   = math.floor (ctrl[2] + 0.5)
	local hi   = math.floor (ctrl[3] + 0.5)
	local cc1  = ctrl[4] > 0
	local shift = math.floor (ctrl[5] + 0.5)
	local cnt  = 1

	local function tx (time, data)
		midiout[cnt] = { time = time, data = data }
		cnt = cnt + 1
	end

	for _, b in pairs (midiin) do
		local t = b["time"]
		local d = b["data"]
		-- channel voice messages only: system messages carry no channel
		if #d >= 2 and d[1] < 0xf0 and (d[1] & 0x0f) == chan then
			local kind = d[1] >> 4
			if kind == 8 or kind == 9 or kind == 10 then
				-- note off, note on, poly pressure: the note decides
				local key = d[2] + shift
				if d[2] >= lo and d[2] <= hi and key >= 0 and key <= 127 then
					if cc1 and kind == 9 and #d == 3 and d[3] > 0 then
						tx (t, { 0xb0 | chan, 1, d[3] })
					end
					if shift == 0 then tx (t, d) else tx (t, { d[1], key, d[3] }) end
				end
			else
				tx (t, d)
			end
		end
	end
end
