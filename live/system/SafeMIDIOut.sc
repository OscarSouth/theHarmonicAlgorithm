SafeMIDIOut {
    var <>midiOut;
    var <>noteOnCounts;
    // Optional hooks for downstream observers (e.g. LED coordinator).
    // onNoteOn / onNoteOff fire after the message is emitted to the device;
    // onControl fires before, and returning true keeps the control off the wire.
    // The internal precautionary noteOff inside noteOn does NOT fire onNoteOff,
    // and a noteOff suppressed by reference-counting does NOT fire onNoteOff
    // either — hooks reflect Tidal-level intent, not every wire-level emit.
    var <>onNoteOn, <>onNoteOff, <>onControl;

    *new { |midiOut|
        ^super.new.init(midiOut);
    }

    init { |mo|
        midiOut = mo;
        noteOnCounts = Dictionary.new;
    }

    noteOn { |chan, note, vel|
        var key = (chan * 128) + note;
        var count = noteOnCounts[key] ? 0;
        // Retrigger: clear this pitch first, but only when it is sounding.
        // Each message costs about 1 ms on the DIN, so an unconditional
        // noteOff would add a third to every chord's spread.
        if(count > 0) { midiOut.noteOff(chan, note, 0) };
        // Send the actual noteOn
        midiOut.noteOn(chan, note, vel);
        // Track reference count
        noteOnCounts[key] = count + 1;
        // Notify observers of the user-intent noteOn
        onNoteOn !? { |fn| fn.value(chan, note, vel) };
    }

    noteOff { |chan, note, vel|
        var key = (chan * 128) + note;
        var count = (noteOnCounts[key] ? 0) - 1;
        if(count <= 0) {
            // Last reference — send the real noteOff
            midiOut.noteOff(chan, note, vel);
            noteOnCounts[key] = 0;
            // Notify observers only when the wire actually sees a noteOff
            onNoteOff !? { |fn| fn.value(chan, note, vel) };
        } {
            // Other patterns still hold this pitch — suppress
            noteOnCounts[key] = count;
        };
    }

    // Handle CC 123 (All Notes Off) and CC 120 (All Sound Off)
    control { |chan, ctlNum, val|
        if((ctlNum == 123) or: { ctlNum == 120 }) {
            // Reset all counts for this channel
            noteOnCounts.keysValuesDo { |key, count|
                if((key div: 128) == chan) {
                    noteOnCounts[key] = 0;
                };
            };
        };
        // Observers see every control first (the LED coordinator reads CC 64 /
        // 121 / 123 and the display protocol). One that returns true has
        // consumed the message, and it does not reach the wire.
        if((onControl !? { |fn| fn.value(chan, ctlNum, val) }) != true) {
            midiOut.control(chan, ctlNum, val);
        };
    }

    // Forward all other MIDIOut methods transparently
    doesNotUnderstand { |selector ... args|
        ^midiOut.performList(selector, args);
    }

    // Object defines stop and reset as no-ops, so they never reach
    // doesNotUnderstand: MIDI Stop (0xFC) and Reset (0xFF) forward here.
    stop { midiOut.stop }
    reset { midiOut.reset }

    // Explicit forwarding for properties accessed directly by SuperDirt
    latency { ^midiOut.latency }
    latency_ { |val| midiOut.latency = val }
    uid { ^midiOut.uid }
    port { ^midiOut.port }
}
