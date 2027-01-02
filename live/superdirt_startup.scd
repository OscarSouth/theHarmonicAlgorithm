(
// This file's own directory, captured at evaluation time: nowExecutingPath is
// nil inside the async s.reboot closure below, so it cannot be read there.
// Keeps paths under live/ machine-independent. The fallback literal is the
// author's own clone and applies only if nowExecutingPath is nil.
~thaLiveDir = thisProcess.nowExecutingPath !? { |pth| pth.dirname } ?? { "/home/os/theHarmonicAlgorithm/live" };
~thaLiveDir.postln;

// MIDI-only rig by default; see the sample-loading block below.
~thaLoadSamples = false;

s.reboot {
  // --- CONFIGURATION CHANGES ---
  // 1. Sample rate.
  // Per platform: on Linux the JACK server dictates the rate and a mismatch
  // fails the boot (PipeWire there is force-clocked to 48000 via
  // clock.force-rate / clock.allowed-rates). On macOS it is left unset, so the
  // server takes the rate the device already runs at: forcing one would
  // re-clock a device another program has open (Mixbus on the Symphonic rig),
  // and nothing here synthesises. thisProcess.platform.name, not
  // Platform.name — see the MIDI list.
  s.options.sampleRate = if (thisProcess.platform.name == \linux) { 48000 } { nil };

  // 2. Audio device, macOS: one device for both sides, chosen by priority from
  //    what CoreAudio offers — the studio's iConnectAUDIO4+ (16 outputs, the
  //    iPad convolution return), else the built-in speakers. Left unset, SC
  //    opens the default input (the MacBook microphone) beside the default
  //    output; when those are different devices scsynth exits during start
  //    ("exited with exit code 0" straight after the driver line) and SuperDirt
  //    never comes up. The AIRA units ("P-6", "S-1") can be put first here when
  //    they are the output. Left unset on Linux: s.options.device names a JACK
  //    *server* there, not an audio device, and ServerOptions.devices raises
  //    "Primitive '_ListAudioDevices' failed" because enumeration is
  //    CoreAudio/PortAudio only; routing belongs in the patchbay.
  if (thisProcess.platform.name != \linux) {
    var wanted = ["iConnectAUDIO4+", "MacBook Pro Speakers"];
    var present = ServerOptions.outDevices;
    var chosen = wanted.detect { |nm| present.includesEqual(nm) };
    if (chosen.notNil) {
      s.options.device = chosen;
      ("====> audio device: " ++ chosen).postln;
    } {
      "====> audio device: none of the priority list found; using the system defaults".postln;
    };
  };

  // 3. Set input channels to 0. This is the simplest way to fix the
  //    sample rate mismatch error if you don't need audio input.
  s.options.numInputBusChannels = 0;

  // --- Standard Options ---
  s.options.numOutputBusChannels = 2;
  s.options.numBuffers = 1024 * 4; // Increased for stability
  s.options.memSize = 8192 * 16;   // Increased for more samples
  s.options.numWireBufs = 64;
  s.options.maxNodes = 1024 * 32;
  s.latency = 0.03; // A slightly higher latency can prevent issues

  s.waitForBoot {
    ~dirt = SuperDirt(2, s);

    // 4. Use the correct path for samples on macOS.
    //    The '~' symbol is a shortcut for your user's home directory (/Users/<you>).
    //    This path points to where the Dirt-Samples quark installs files.
    // MIDI-only rig: Tidal never touches audio hardware, so Dirt-Samples costs
    // ~444 MB of RAM and ~40 s of boot for banks that are never played. Set
    // ~thaLoadSamples = true above s.reboot for sample-based work.
    //
    // Platform.userAppSupportDir resolves per platform:
    //   macOS -> ~/Library/Application Support/SuperCollider
    //   Linux -> ~/.local/share/SuperCollider
    // A literal path loads zero samples on the other platform and warns "no
    // folders found in paths", which reads as a missing quark.
    if(~thaLoadSamples == true) {
      ~dirt.loadSoundFiles(Platform.userAppSupportDir +/+ "downloaded-quarks/Dirt-Samples/*");
    } {
      "====> samples skipped (MIDI-only rig). ~thaLoadSamples = true to load.".postln;
    };

    s.sync;
    ~dirt.start(57120, [0, 1]);

    // A note with no length of its own ends at 99.9% of its slot, so its
    // note-off leaves before the next onset instead of queueing beside it on
    // the DIN (about 1 ms per message). Notes that set legato or sustain keep
    // theirs: the drums' fixed sustain, and subKick's and kmap's legato 1.
    ~dirt.orbits.do { |orbit| orbit.set(\legato, 0.999) };

    // MIDI setup: Auto-fallback through priority list
    MIDIClient.init;

    ~midiFound = false;

    // Order of priority: [Device Name, Port Name]
    // Two different philosophies, one per platform.
    //
    // NOTE: thisProcess.platform.name -- NOT Platform.name, which returns the
    // string "Platform" (the class name) and compares false against \linux.
    ~midiPriorities = if (thisProcess.platform.name == \linux) {
      // LINUX: bind the kernel's always-present virtual port and let an ALSA
      // sequencer connection carry it onward to hardware. Deliberately hardware-agnostic --
      // swap or replug an interface and nothing here changes.
      //
      // A direct device binding is not stable on Linux: the PipeWire node name
      // embeds the USB bus path ("CME Pro U2MIDI Pro at usb-0000:00:14-0-3-3-
      // full speed") and changes whenever the device enumerates on a different
      // socket.
      //
      // MIDI therefore reaches hardware only if something connects Midi Through
      // to a device -- see local/bin/autoconnect, started by
      // live/system/bin/livecode. Connect it over the ALSA sequencer (aconnect),
      // not through PipeWire's Midi-Bridge: the bridge moves MIDI once per graph
      // cycle, delaying every message by one quantum (21.3 ms at 1024/48000).
      // No fallback entries: Midi Through always exists, so nothing below it is
      // reachable.
      [ ["Midi Through", "Midi Through Port-0"] ]
    } {
      // macOS: CoreMIDI has no always-present virtual port unless the IAC
      // Driver is enabled, so bind the device itself, by priority.
      [ ["U2MIDI Pro", "U2MIDI Pro"],
        ["iConnectAUDIO4+", "DIN"],
        ["P-6", "MIDI IN"],
        ["S-1", "MIDI IN"],
        ["IAC Driver", "Bus 1"] ]
    };

    ~midiPriorities.do { |pair|
      var devName = pair[0];
      var portName = pair[1];

      // Only try connecting if we haven't found one yet
      if(~midiFound.not) {
        try {
          // Exact (device, port) match first -- preserves macOS behaviour.
          var chosen = MIDIClient.destinations.detect { |endpoint|
            (endpoint.device == devName) && (endpoint.name == portName)
          };

          // Port names are platform-specific: ALSA appends " MIDI n"
          // ("U2MIDI Pro MIDI 1" vs CoreMIDI's "U2MIDI Pro"), and the AIRA units
          // differ again ("P-6 MIDI 1" vs "MIDI IN"). Match on the DEVICE, which
          // is the stable identity; the port name only disambiguates. An
          // exact-pair-only match binds a lower-priority device while still
          // reporting success.
          chosen = chosen ?? { MIDIClient.destinations.detect { |endpoint|
            endpoint.device == devName
          }};

          if(chosen.notNil) {
            ~midiTHRU = MIDIOut.newByName(chosen.device, chosen.name);
            ~midiTHRU.latency = 0.0;
            // Keep a handle on the SafeMIDIOut wrapper so the LED coordinator
            // can register noteOn/noteOff/control hooks on it later.
            ~midiSafe = SafeMIDIOut(~midiTHRU);
            ~dirt.soundLibrary.addMIDI(\thru, ~midiSafe);

            ~midiFound = true; // Stop looking

            // Post a specific warning if we fell back to the IAC Driver
            if(devName == "IAC Driver") {
              "====> INFO: Using fallback IAC Driver. (External MIDI interfaces were not detected)".postln;
            } {
              ("====> SUCCESS: SuperDirt connected to MIDI interface: " ++ devName).postln;
            };
          };
        } { |err|
          // An error while binding moves on to the next device, and says why.
          ("====> MIDI: binding " ++ devName ++ " failed: " ++ err.errorString).postln;
        };
      };
    };

    if(~midiFound.not) {
      "====> WARNING: No priority MIDI interfaces were found. MIDI thru is disabled.".postln;
    };

    // A second port: the IAC bus, where it stands beside the port bound
    // above. Channels 17-32 play on it (SafeMIDIOut sends each block of
    // sixteen to its own output), so soft synths on this machine and a module
    // on the interface each keep sixteen channels. With no second port the
    // block plays on the first.
    if(~midiFound) {
      var bus = MIDIClient.destinations.detect { |endpoint|
        (endpoint.device == "IAC Driver") && (endpoint.name == "Bus 1")
      };
      if(bus.notNil and: { bus.uid != ~midiTHRU.uid }) {
        ~midiSecond = MIDIOut.newByName(bus.device, bus.name);
        ~midiSecond.latency = 0.0;
        ~midiSafe.second = ~midiSecond;
        "====> second port: IAC Driver Bus 1 (channels 17-32)".postln;
      } {
        "====> one MIDI port (channels 17-32 play on it too)".postln;
      };
    };

    // Holds one port's messages back by a time in seconds, to bring a module
    // on the wire and synths heard through audio buffers onto the same beat.
    // Tidal: `portLag 1 0.015`.
    ~portLag = { |port, secs|
      var out = switch(port.asInteger, 1, { ~midiTHRU }, 2, { ~midiSecond });
      if(out.notNil) {
        out.latency = secs.max(0);
        ("====> port " ++ port.asInteger ++ " held back " ++ (secs.max(0) * 1000).round(0.1) ++ " ms").postln;
      } {
        ("====> there is no port " ++ port).postln;
      };
    };
    // A machine keeps its lag in live/local/ports.scd (`~portLag.(1, 0.015);`),
    // run here so it holds from every start of SuperCollider.
    if(File.exists(~thaLiveDir +/+ "local" +/+ "ports.scd")) {
      this.executeFile(~thaLiveDir +/+ "local" +/+ "ports.scd");
    };

    // OSC "Backdoor": interprets the string it is sent. sclang listens on
    // every interface, so the sender is checked: only this machine may ask.
    OSCdef.new(
      \runCode,
      { |msg, time, addr|
        if(addr.ip == "127.0.0.1") { msg[1].asString.interpret };
      },
      '/run-code', nil, 57121
    );

    // Pushes the console's content above the visible panel, leaving it blank.
    // qlink-bridge.scd calls it as the last startup output; Tidal's `sdc`
    // calls it through the backdoor above.
    ~consoleClear = { 40.do { "".postln } };

    // ----------------------------------------------------------------------
    // LED coordinator: passive pitch-class LED state machine.
    // Loads system/led-coordinator.scd, hooks into the SafeMIDIOut wrapper
    // (~midiSafe), and watches the bass-instrument channels. See that file's
    // header for design rationale.
    // ----------------------------------------------------------------------
    if(~midiFound and: { ~midiSafe.notNil }) {
      this.executeFile(~thaLiveDir +/+ "system" +/+ "led-coordinator.scd");
      ~ledCoordinator.init(~midiSafe);
      ~midiSafe.onNoteOn  = { |c, n, v| ~ledCoordinator.onNoteOn(c, n, v) };
      ~midiSafe.onNoteOff = { |c, n, v| ~ledCoordinator.onNoteOff(c, n, v) };
      ~midiSafe.onControl = { |c, ct, v| ~ledCoordinator.onControl(c, ct, v) };
      // The watch list is the studio map's and reads no rig: on the orchestral
      // rigs (JV-1010, NanoSynth, Symphonic) ch 8 is the timpani, and the ring
      // follows it there.
      ~ledCoordinator.watch(7, nil);          // ch 8  = lineHarmony, all notes
      ~ledCoordinator.watch(9, (12..23));     // ch 10 = subKick range only
      "====> LED coordinator wired to SafeMIDIOut on ch 8 + ch 10 (subKick range).".postln;
    };

    // The MPC Studio's pads as a pitch matrix; see system/mpc-studio.scd.
    if(~midiFound and: { MIDIClient.sources.any { |e| e.device == "MPC Studio" } }) {
      this.executeFile(~thaLiveDir +/+ "system" +/+ "mpc-studio.scd");
    };

    "SuperDirt is ready.".postln;
    File(Platform.userAppSupportDir ++ "/sc_ready", "w").write(Date.getDate.stamp).close;
  };
};
)

// ============================================================================
// SafeMIDIOut
// ============================================================================
//
// Precautionary Note Off + reference-counted Note Off suppression, plus the
// onNoteOn / onNoteOff / onControl observer hooks that led-coordinator.scd
// binds to. SuperDirt schedules each event's Note Off independently, so two
// overlapping patterns on the same pitch cut each other short; this fixes that.
//
// The class lives at live/system/SafeMIDIOut.sc.
//
// INSTALL BY SYMLINK, never a copy. A copy diverges from the repository
// silently: if this class lacks the onNoteOn / onNoteOff / onControl hooks that
// led-coordinator.scd binds to, the startup aborts before writing sc_ready and
// the launcher waits indefinitely with no error printed.
//
//   scripts/install-linux.sh does this for you. By hand:
//     ln -sfn "$PWD/live/system/SafeMIDIOut.sc" "<Platform.userExtensionDir>/SafeMIDIOut.sc"
//   where Platform.userExtensionDir is
//     macOS  ~/Library/Application Support/SuperCollider/Extensions
//     Linux  ~/.local/share/SuperCollider/Extensions
//
// Then recompile the class library (Ctrl+Shift+L, or restart sclang).
// ============================================================================
