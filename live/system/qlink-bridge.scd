(
	~statusFilePath = Platform.userAppSupportDir ++ "/sc_status.line";
	~maxVal = 127*2;
	~osc = NetAddr.new("127.0.0.1", 6010);
	// The Q-Links (CC 100-110) and the 12 Step's expression pedal (CC 111) arrive
	// on MIDI channel 10. Channel 10 is filtered out of the JV-1010's feed at the
	// U6 (home: the U6MIDI hub after the X3; studio: they reach the NanoSynth,
	// which ignores them), so these CCs never reach a JV part. Tidal sends nothing
	// on CC 100-111 of channel 10 (the S-1's CCs 102-107 travel on the S-1's
	// channel), so its own stream (heard back via Midi Through) cannot alias them.
	~qlinkChan = 9;  // MIDI channel 10, zero-based

	// --- INITIALIZATION: 4 encoders, 7 new absolute CCs ---
	// The four encoders start at the midpoint, or where the MPC Studio's
	// controls stand when its bridge (mpc-studio.scd) holds the same four values.
	// A bridge sent again into a running session keeps the values it had, so
	// the controls do not jump.
	~qlinkValues = ~qlinkValues ?? {
		(~mpcQ !? { |q| q * ~maxVal } ?? { (~maxVal / 2).asInteger.dup(4) }) ++
		Array.fill(7, 64)                 // 7 Absolute CCs starting at midpoint (64)
	};

	// This function remains UNCHANGED. It only monitors the first 4 values.
	~updateStatusLine = {
		var statusFile, scaledValues, formattedStrings, finalString;

		scaledValues = ~qlinkValues[0..3].collect { |val| (val / ~maxVal).round(0.01) };
		
		formattedStrings = scaledValues.collect { |val|
			var str = val.asString;
			str = str ++ "0";
			str = str.keep(4);
			str;
		};
		
		finalString = formattedStrings.join("\t");

		statusFile = File(~statusFilePath, "w");
		if(statusFile.isOpen) {
			statusFile.write(finalString);
			statusFile.close;
		};
	};

	~updateStatusLine.value;
	MIDIIn.connectAll;

	// --- NEW: Logic to handle both encoders and absolute CCs ---
	// Keyed, so a bridge sent again replaces this responder: a second one
	// beside it would count every encoder step twice.
	MIDIdef.cc(\qlinkBridge, { |val, num, chan, src|
		var index, oscValue;
		// Listen for all CCs from 100 to 110
		if (chan == ~qlinkChan and: { (100..110).includes(num) }) {
			index = num - 100;
			
			// If it's a relative encoder (index 0-3)
			if (index < 4) {
				if (val == 127) { ~qlinkValues[index] = ~qlinkValues[index] + 1 };
				if (val == 0)   { ~qlinkValues[index] = ~qlinkValues[index] - 1 };
				~qlinkValues[index] = ~qlinkValues[index].clip(0, ~maxVal);
				oscValue = ~qlinkValues[index] / ~maxVal;
			} {
				// If it's an absolute CC (index 4-10)
				~qlinkValues[index] = val; // Store the direct value (0-127)
				oscValue = val / 127.0;    // Scale it to 0.0-1.0 for Tidal
			};
			
			// Update the display (only shows encoders) and send the OSC message
			~updateStatusLine.value;
			~osc.sendMsg("/ctrl", num.asString, oscValue);
			// Per-CC echo ("CC101 → 0.433"), one line per message; off so the
			// SuperDirt console panel stays blank. Uncomment to watch values.
			// ("CC" ++ num.asString ++ " → " ++ oscValue.round(0.001).asString).postln;
		};

		// Additional absolute CCs (outside 100-110 range)
		if (chan == ~qlinkChan and: { [111].includes(num) }) {
			oscValue = val / 127.0;
			~osc.sendMsg("/ctrl", num.asString, oscValue);
			// Per-CC echo, as above.
			// ("CC" ++ num.asString ++ " → " ++ oscValue.round(0.001).asString).postln;
		};
	});

	"✅ Qlink Bridge with Absolute CCs is active.".postln;
	// The bridge is the last startup output: blank the console panel after it.
	~consoleClear.value;
)

// ============================================================================
// Launching
// ============================================================================
//
// This file is not loaded at startup. It is pushed into a running interpreter
// through the /run-code OSC backdoor that superdirt_startup.scd opens on 57121,
// so the bridge can be re-injected mid-session without restarting the server.
//
// live/system/bin/livecode does that as part of starting the rig; `livecode --attach`
// injects it into a SuperCollider that is already up. See
// documents/LIVE_ENVIRONMENT.md.
// ============================================================================
