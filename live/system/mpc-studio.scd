(
// The MPC Studio mk2 as an instrument that follows the harmony.
//
// PADS. Each of the sixteen plays a note of the mode in force on the
// instrument `pads` names, through the same guarded output as Tidal, and is
// lit by its part in the harmony: the chord's root white, chord tones bright,
// the pentatonic as faint as the pad goes, the rest of the mode unlit.
//
// BLENDS. `pads` may name several instruments, each a line with its own steps.
// A step is counted from the pad's note through the line's layer: 0 is the
// note itself, 1 the next chord tone above it on the triad, or the next note
// of the mode. A line sounds while the kinetics are in its band, as a line of
// a block does, and a pad keeps the lines it was struck with until it lifts.
// Steps that are a pattern play in tempo from the strike until the lift, each
// note reading the harmony then in force; one note as long as its pattern is
// simply held. A note outside an instrument's range is left to the others.
//
// PRESSURE. A pad's strike sets its loudness. Once the pad is pressed harder
// than it was struck, its pressure is sent as a controller (CC 1, dynamics on
// a sampler whose sustained sounds follow it) and the loudness follows the
// finger up and back down until the pad lifts, on every instrument of the
// blend; a pattern's later notes are struck at it. With several pads held the
// hardest pressed leads: the controller belongs to the channel, not the note.
//
// BANK BUTTONS. D, C, B and A are four octaves, D the lowest, across the
// instrument's range. While the pads are on all four glow white and the one in
// force is red. Pressing the jog wheel returns the pads to their home octave.
//
// TOUCH STRIP. Its position is a control Tidal reads (`strip`, 0 at the bottom
// to 1 at the top, held where the finger leaves it). Its nine lights show
// where the kinetics stand: through a form with a length they fill from the
// top down, the start at the top; where kinetics are a level (the strip's own,
// or a pedal's) one light sits at the level, with a short trail as it moves.
//
// THE FOUR VALUES. The studio's four Q-Links, 0 to 1 each, on four kinds of
// control; Tidal reads them under the Q-Links' own names (qlink1-4).
//   1  the jog wheel, a rotary: a slow turn is fine, a flick covers ground.
//   2  - and + ramp it while held, the whole range in sixteen seconds. Tune
//      held with + (Shift with -) doubles the ramp and the opposite one halves
//      it; let go of the ramp first and the value snaps to that button's end.
//      Alone, Shift is 0 and Tune is 1; - and + together are 0.5.
//   3  the ten transport buttons, tenths: Rec 0 to Play Start 0.4 along the
//      bottom, < 0.5 to >> 0.9 above. A double tap on the last is 1.
//   4  the eight buttons above them, eighths: Main 0 to Tap Tempo 0.375, Mode
//      0.5 to Undo 0.875. A double tap on the last is 1.
// A row of buttons is lit as a bar: dim below the value, bright at it, all
// bright at 1. + and - go dark at the end they cannot pass and both shine at
// the middle; Shift and Tune shine at 0 and 1. The wheel's value has no lamp:
// it is in the terminal's status line with the other three.
//
// The layout, the octaves and the strip's reading are worked out in
// src/Harmonic/Interface/Tidal/Devices/MPCStudio.hs and arrive as:
//
//   /mpc/pads    <channel 1-16, 0 = off> [<home: MIDI note of the bottom-left pad's C>
//                [<low: the C of bank D>]]
//   /mpc/blend   <home> <low> <lines>, then for each line: <channel 1-16>
//                <lowest note> <highest note> <layer 0-7> <octave> <band from>
//                <band to> <period in cycles> <notes>, and for each note
//                <onset> <length> (in cycles) <step>
//   /mpc/harmony <16 pitches, semitones above the bottom-left pad's C>
//                <16 shades, 0-3> [<cycles a second>, then the pitch classes of
//                each of the eight layers, every list behind its length]
//   /mpc/kinetics <level 0-1>
//   /mpc/strip   <0 a form's position | 1 a level> <segment 0-8 from the top>
//
// The device is used over its plain MIDI port ("MPC Public") with no driver
// and none of the MPC software running. Its numbers below were read off the
// unit. The only system-exclusive message sent is the pad colour,
// F0 47 47 4A 65 00 04 <pad> <r> <g> <b> F7. Send it no other: the neighbouring
// commands on this family of controllers write to the device's memory. Button
// and strip lights are plain control changes.
var named = { |list| list.detect { |e| (e.device == "MPC Studio") and: { e.name == "MPC Public" } } };
var src = named.(MIDIClient.sources);
var dst = named.(MIDIClient.destinations);
// pad 1 (bottom-left) to pad 16, as the notes the pads send on channel 10
var padNotes  = [37, 36, 42, 82, 40, 38, 46, 44, 48, 47, 45, 43, 49, 55, 51, 53];
// on channel 1: the bank buttons D C B A, the strip touched, the jog wheel pressed
var bankNotes = [38, 37, 36, 35];
var stripTouch = 78, jogPress = 111;
// on channel 1: the strip's position, the jog wheel's turn, the strip's lights bottom to top
var stripCC = 33, jogCC = 100, stripLights = (57..65);
// a bank button's lamp: 0 off, 1 white, 2 red, 3 bright white, 4 bright red
var lampIdle = 1, lampOn = 4;
var pressureFloor = 8;             // a held note never fades below this
// The four values' buttons on channel 1, each [note, lamp dim, lamp bright].
// A lamp of one colour takes 1 and 2; one of two takes 1 and 4, its second colour.
var minus = [55, 1, 2], plus = [54, 1, 2], toZero = [49, 1, 4], toOne = [79, 1, 4];   // Shift, Tune
// Rec, Overdub, Stop, Play, Play Start; then <, >, Locate, <<, >>
var tenths  = [[73, 1, 2], [80, 1, 2], [81, 1, 2], [82, 1, 2], [83, 1, 2],
               [68, 1, 2], [69, 1, 2], [70, 1, 2], [71, 1, 2], [72, 1, 2]];
// Main, TC, Automation, Tap Tempo; then Mode, Quantize, Zoom, Undo
var eighths = [[52, 1, 4], [15, 1, 2], [75, 1, 4], [53, 1, 4],
               [114, 1, 2], [12, 1, 4], [66, 1, 4], [67, 1, 4]];
// The wheel clicks 32 times a turn: a slow turn moves a quarter of the range,
// and clicks closer together than jogGap seconds count for more, up to jogFast.
var jogStep = 1 / 128, jogFast = 4, jogGap = 0.06, jogAt = 0;
var rampSecs = 16, rampTick = 0.02;   // - and + cross the range in rampSecs
var doubleTap = 0.35;                 // seconds between the two taps that make 1
var tap = [nil, 0];                   // the last row button pressed, and when
var fader, ramper;

var noteLength = 0.95;             // of a pattern note's written length, so a repeated note is struck again

// One note a channel. Lines that meet on a pitch (sections that share a
// channel, on a unison; two pads an octave apart) strike it once, and it ends
// when the last of them lets go.
var holders = IdentityDictionary.new;   // channel * 128 + pitch -> the voices holding it
var noteOn = { |chan, pitch, loud|
	var key = chan * 128 + pitch, n = holders[key] ? 0;
	if (n == 0) { ~midiSafe.noteOn(chan, pitch, loud) };
	holders[key] = n + 1;
};
var noteOff = { |chan, pitch|
	var key = chan * 128 + pitch, n = (holders[key] ? 1) - 1;
	if (n > 0) { holders[key] = n } { holders.removeAt(key); ~midiSafe.noteOff(chan, pitch, 0) };
};

// The loudest claim among the pads being pressed harder than they were struck,
// on every channel that pad sounds.
var pressure = {
	var lead = nil;
	16.do { |i|
		if (~mpcHeld[i].notNil and: { ~mpcPress[i].notNil }) {
			if (lead.isNil or: { ~mpcPress[i] > ~mpcPress[lead] }) { lead = i };
		};
	};
	lead !? {
		var chans = ~mpcHeld[lead][\voices].collect { |v| v[\chan] }.asSet.asArray.sort;
		var val = ~mpcPress[lead].max(pressureFloor);
		if (~mpcSent != [chans, val]) {
			chans.do { |chan| ~midiSafe.control(chan, ~mpcPressureCC, val) };
			~mpcSent = [chans, val];
		};
	};
};

var release = { |i|
	~mpcHeld[i] !? { |h|
		h[\voices].do { |v|
			v[\routine] !? { |r| r.stop };
			v[\sounding].do { |pitch| noteOff.(v[\chan], pitch) };
			v[\sounding].clear;
		};
	};
	~mpcHeld[i] = nil;
	~mpcPress[i] = nil;
};

// The note a number of steps from a pitch through a set of pitch classes:
// 0 is the pitch itself, whether or not the set holds it.
var stepFrom = { |pcs, pitch, steps|
	var q = pitch, left = steps.abs, way = steps.sign;
	if (pcs.size > 0) {
		while { left > 0 and: { q >= 0 } and: { q <= 127 } } {
			q = q + way;
			if (pcs.includes(q % 12)) { left = left - 1 };
		};
	};
	q
};

// A kinetics band holds a level as a block's line does: from its lower edge
// up to its upper, and the upper too where that is the top.
var inBand = { |lo, hi, x| (x >= lo) and: { (x < hi) or: { (hi >= 1) and: { x <= hi } } } };

// One pad struck: every line whose band holds the kinetics starts from the
// pad's note as it stands now.
var strike = { |i, vel|
	var pad = ~mpcBase + ~mpcPitches[i];
	var held = (vel: vel, voices: List.new);
	~mpcHeld[i] = held;
	~mpcSent = nil;                        // the strike has set the loudness afresh
	~mpcBlend.do { |ln|
		var chan = ln[0], lo = ln[1], hi = ln[2], layer = ln[3], octave = ln[4], period = ln[7], notes = ln[8];
		if (~mpcLevel.isNil or: { inBand.(ln[5], ln[6], ~mpcLevel) }) {
			var voice = (chan: chan, sounding: List.new);
			var start = { |step, loud|
				var pitch = stepFrom.(~mpcLayers[layer], pad, step) + (12 * octave);
				if (pitch >= lo and: { pitch <= hi } and: { voice[\sounding].includes(pitch).not }) {
					noteOn.(chan, pitch, loud);
					voice[\sounding].add(pitch);
					pitch
				} { nil }
			};
			held[\voices].add(voice);
			if (notes.size == 1 and: { notes[0][0] == 0 } and: { notes[0][1] >= period }) {
				start.(notes[0][2], vel);
			} {
				voice[\routine] = Routine {
					var at = 0;
					loop {
						notes.do { |n|
							var pitch;
							((n[0] - at).max(0) / ~mpcCps).wait;
							at = n[0];
							pitch = start.(n[2], (~mpcPress[i] ? vel).max(1));
							pitch !? {
								SystemClock.sched(n[1] * noteLength / ~mpcCps, {
									if (voice[\sounding].includes(pitch)) {
										noteOff.(chan, pitch);
										voice[\sounding].remove(pitch);
									};
									nil
								});
							};
						};
						((period - at).max(0.001) / ~mpcCps).wait;
						at = 0;
					};
				}.play(SystemClock);
			};
		};
	};
};

// Only the lights that have changed are sent.
var drawStrip = {
	9.do { |seg|
		if (~mpcStripLit[seg] != ~mpcStripLevel[seg]) {
			~mpcOut.control(0, stripLights[8 - seg], ~mpcStripLevel[seg]);   // segment 0 is the top
			~mpcStripLit[seg] = ~mpcStripLevel[seg];
		};
	};
};

// One light at a segment; the lights it has left fade out behind it.
var dot = { |seg|
	~mpcStripDot = seg;
	~mpcStripLevel[seg] = 127;
	drawStrip.value;
	if (fader.isNil or: { fader.isPlaying.not }) {
		fader = Routine {
			while { ~mpcStripLevel.any { |l, i| (i != ~mpcStripDot) and: { l > 0 } } } {
				0.04.wait;
				~mpcStripLevel = ~mpcStripLevel.collect { |l, i|
					if (i == ~mpcStripDot) { 127 } { if (l < 4) { 0 } { (l * 0.75).asInteger } }
				};
				drawStrip.value;
			};
		}.play(AppClock);
	};
};

var drawBanks = {
	4.do { |k|
		var lit = if (~mpcBlend.isEmpty) { 0 } { if (~mpcBase == (~mpcLow + (12 * k))) { lampOn } { lampIdle } };
		if (~mpcBankLit[k] != lit) {
			~mpcOut.control(0, bankNotes[k], lit);
			~mpcBankLit[k] = lit;
		};
	};
};

var setBase = { |c|
	~mpcBase = c.clip(0, 108);
	drawBanks.value;
};

// Only a lamp that has changed is sent.
var lamp = { |note, val|
	if (~mpcLamp[note] != val) {
		~mpcOut.control(0, note, val);
		~mpcLamp[note] = val;
	};
};

var held = { |button| ~mpcDown.includes(button[0]) };

// +1 while + alone is held, -1 for - alone, 0 otherwise
var rampDir = { (if (held.(plus)) { 1 } { 0 }) - (if (held.(minus)) { 1 } { 0 }) };

var drawRamp = {
	var v = ~mpcQ[1], dir = rampDir.value;
	lamp.(plus[0],  if (dir > 0 or: { v == 0.5 }) { plus[2] }  { if (v >= 1) { 0 } { plus[1] } });
	lamp.(minus[0], if (dir < 0 or: { v == 0.5 }) { minus[2] } { if (v <= 0) { 0 } { minus[1] } });
	lamp.(toZero[0], if (v <= 0) { toZero[2] } { toZero[1] });
	lamp.(toOne[0],  if (v >= 1) { toOne[2] }  { toOne[1] });
};

var drawRow = { |i, buttons|
	var v = ~mpcQ[i], head = (v * buttons.size).round.asInteger;
	buttons.do { |b, k|
		lamp.(b[0], if (v >= 1 or: { k == head }) { b[2] } { if (k < head) { b[1] } { 0 } });
	};
};

var drawValues = { drawRamp.value; drawRow.(2, tenths); drawRow.(3, eighths) };

// Tidal reads the four as the Q-Links' controls, and the Q-Link bridge's
// status line shows them.
var tell = { |i|
	~mpcTidal.sendMsg("/ctrl", (100 + i).asString, ~mpcQ[i]);
	~qlinkValues !? { |q| q[i] = ~mpcQ[i] * ~maxVal; ~updateStatusLine.value };
};

var setValue = { |i, v|
	v = v.clip(0, 1).asFloat;
	if (~mpcQ[i] != v) { ~mpcQ[i] = v; tell.(i) };
	drawValues.value;
};

// The ramp runs while one of - and + is held alone.
var ramp = {
	if (ramper.isNil or: { ramper.isPlaying.not }) {
		ramper = Routine {
			while { rampDir.value != 0 } {
				var dir = rampDir.value;
				var onward = if (dir > 0) { toOne } { toZero }, back = if (dir > 0) { toZero } { toOne };
				var speed = (if (held.(onward)) { 2 } { 1 }) * (if (held.(back)) { 0.5 } { 1 });
				setValue.(1, ~mpcQ[1] + (dir * speed * rampTick / rampSecs));
				rampTick.wait;
			};
			drawRamp.value;
		}.play(SystemClock);
	};
};

var rampPress = { |num|
	var ramping = held.(plus) or: { held.(minus) };
	~mpcDown.add(num);
	case
	{ num == toZero[0] } { if (ramping.not) { setValue.(1, 0) } }
	{ num == toOne[0] }  { if (ramping.not) { setValue.(1, 1) } }
	{ held.(plus) and: { held.(minus) } } { setValue.(1, 0.5) }
	{ ramp.value };
	drawRamp.value;
};

// Letting go of the ramp while Shift or Tune is still down takes the value
// to that button's end.
var rampRelease = { |num|
	~mpcDown.remove(num);
	if (num == plus[0] or: { num == minus[0] }) {
		if (held.(plus) or: { held.(minus) }) { ramp.value } {
			if (held.(toZero) and: { held.(toOne).not }) { setValue.(1, 0) };
			if (held.(toOne) and: { held.(toZero).not }) { setValue.(1, 1) };
		};
	};
	drawRamp.value;
};

var rowPress = { |i, buttons, n|
	var now = Main.elapsedTime, num = buttons[n][0];
	var again = (n == (buttons.size - 1)) and: { tap[0] == num } and: { (now - tap[1]) < doubleTap };
	tap = [num, now];
	setValue.(i, if (again) { 1 } { n / buttons.size });
};

var rampButton = { |num| [minus, plus, toZero, toOne].any { |b| b[0] == num } };

if (src.isNil or: { dst.isNil } or: { ~midiSafe.isNil }) {
	"====> MPC Studio: not connected; the pad matrix is off.".postln;
} {
	~mpcOut     = MIDIOut.newByName(dst.device, dst.name).latency_(0);
	~mpcTidal   = NetAddr("127.0.0.1", 6010);   // Tidal's controls, as the Q-Link bridge sends them
	// What the pads sound, a line each: [channel from 0, lowest note, highest
	// note, layer, octave, band from, band to, period, [[onset, length, step] …]].
	// Empty while the pads are off.
	~mpcBlend   = [];
	~mpcLayers  = [0, 2, 4, 5, 7, 9, 11] ! 8;   // each layer's pitch classes, until Tidal says
	~mpcCps     = 1.5;                 // cycles (beats) a second, until Tidal says
	~mpcLevel   = nil;                 // the kinetics; nil until Tidal says, and every line sounds
	~mpcHome    = 48;                  // the bottom-left pad's C, as the instrument starts
	~mpcLow     = 24;                  // the C of bank D
	~mpcBase    = 48;                  // the bottom-left pad's C now
	~mpcPitches = [0, 4, 9, 14, 2, 7, 12, 17, 5, 11, 16, 21, 9, 14, 19, 23];   // C major
	~mpcShades  = 0 ! 16;
	~mpcHeld    = nil ! 16;            // each held pad: its strike velocity and its lines' voices
	~mpcPress   = nil ! 16;            // a pad's pressure, once it has passed its strike
	~mpcSent    = nil;                 // the [channels, value] last sent for pressure
	~mpcPressureCC = 1;
	~mpcLit     = nil ! 16;            // the colour last sent to each pad
	~mpcBankLit = nil ! 4;
	~mpcStripMode  = nil;              // 0 a form's position, 1 a level; nil until Tidal says
	~mpcStripLevel = 0 ! 9;            // each light's brightness, top first
	~mpcStripLit   = nil ! 9;
	~mpcStripDot   = nil;
	~mpcTouching   = false;
	~mpcQ    = 0.0 ! 4;                // the four values, as Tidal reads them before anything moves
	~mpcDown = IdentitySet.new;        // which of -, +, Shift and Tune are held
	~mpcLamp = IdentityDictionary.new; // the value last sent to each button's lamp
	// other mode notes, pentatonic, chord tones, root: r g b, 0-127
	~mpcPalette = [[0, 0, 0], [0, 4, 4], [0, 127, 100], [127, 127, 127]];

	// Only the pads whose colour has changed are sent.
	~mpcPaint = {
		16.do { |i|
			var rgb = if (~mpcBlend.isEmpty) { [0, 0, 0] } { ~mpcPalette[~mpcShades[i]] };
			if (~mpcLit[i] != rgb) {
				~mpcOut.sysex(Int8Array[0xF0, 0x47, 0x47, 0x4A, 0x65, 0x00, 0x04, i, rgb[0], rgb[1], rgb[2], 0xF7]);
				~mpcLit[i] = rgb;
			};
		};
	};

	MIDIIn.connectAll;

	// A pad keeps the pitch it was struck at until it is lifted, so a note held
	// across a change of harmony or octave still ends.
	MIDIdef.noteOn(\mpcNoteOn, { |vel, num, chan|
		var i = padNotes.indexOf(num), bank = bankNotes.indexOf(num);
		if (chan == 0) {
			if (num == jogPress) { setBase.(~mpcHome) };
			if (num == stripTouch) { ~mpcTouching = true };
			if (bank.notNil and: { vel > 0 }) { setBase.(~mpcLow + (12 * bank)) };
			if (vel > 0) {
				if (rampButton.(num)) { rampPress.(num) };
				tenths.detectIndex { |b| b[0] == num } !? { |n| rowPress.(2, tenths, n) };
				eighths.detectIndex { |b| b[0] == num } !? { |n| rowPress.(3, eighths, n) };
			};
		};
		if (chan == 9 and: { i.notNil }) {
			release.(i);
			if (vel > 0 and: { ~mpcBlend.notEmpty }) { strike.(i, vel) };
		};
	}, srcID: src.uid);

	MIDIdef.noteOff(\mpcNoteOff, { |vel, num, chan|
		var i = padNotes.indexOf(num);
		if (chan == 0 and: { num == stripTouch }) { ~mpcTouching = false };
		if (chan == 0 and: { rampButton.(num) }) { rampRelease.(num) };
		if (chan == 9 and: { i.notNil }) { release.(i); pressure.value };
	}, srcID: src.uid);

	MIDIdef.polytouch(\mpcPressure, { |val, num, chan|
		var i = padNotes.indexOf(num);
		if (chan == 9 and: { i.notNil } and: { ~mpcHeld[i].notNil }) {
			if (~mpcPress[i].notNil or: { val > ~mpcHeld[i][\vel] }) {
				~mpcPress[i] = val;
				pressure.value;
			};
		};
	}, srcID: src.uid);

	MIDIdef.cc(\mpcControls, { |val, num, chan|
		if (chan == 0) {
			// the jog wheel: 1 for a click clockwise, 127 back
			if (num == jogCC) {
				var now = Main.elapsedTime, way = if (val < 64) { 1 } { -1 };
				var reach = (jogGap / (now - jogAt).max(0.001)).clip(1, jogFast);
				jogAt = now;
				setValue.(0, ~mpcQ[0] + (way * jogStep * reach));
			};
			if (num == stripCC) {
				~mpcTidal.sendMsg("/ctrl", "strip", val / 127);
				if (~mpcStripMode != 0) { dot.(8 - (val / 127 * 9).floor.clip(0, 8).asInteger) };
			};
		};
	}, srcID: src.uid);

	// The pads placed and painted afresh for what they now sound.
	~mpcPlace = { |home, low|
		~mpcHome = home;
		~mpcLow  = low;
		setBase.(~mpcHome);
		~mpcPaint.value;
		4.do { |q| tell.(q) };         // a Tidal just started agrees with the lamps
	};

	// A channel by number: one line on the pad's own note, any note, always on.
	OSCdef(\mpcPads, { |msg|
		var c = msg[1].asInteger, home = (msg[2] ? 48).asInteger;
		16.do { |i| release.(i) };
		~mpcBlend = if (c >= 1 and: { c <= 16 }) { [[c - 1, 0, 127, 2, 0, 0, 1, 1, [[0, 1, 0]]]] } { [] };
		~mpcPlace.(home, (msg[3] ? (home - 12)).asInteger);
	}, '/mpc/pads');

	OSCdef(\mpcBlendIn, { |msg|
		var at = 4, lines = msg[3].asInteger;
		16.do { |i| release.(i) };
		~mpcBlend = lines.collect {
			var head = msg[at .. at + 8], count = msg[at + 8].asInteger;
			var notes = count.collect { |n| [msg[at + 9 + (3 * n)], msg[at + 10 + (3 * n)], msg[at + 11 + (3 * n)].asInteger] };
			at = at + 9 + (3 * count);
			[head[0].asInteger - 1, head[1].asInteger, head[2].asInteger, head[3].asInteger.clip(0, 7), head[4].asInteger,
				head[5], head[6], head[7], notes]
		};
		~mpcPlace.(msg[1].asInteger, msg[2].asInteger);
	}, '/mpc/blend');

	OSCdef(\mpcHarmony, { |msg|
		if (msg.size >= 33) {
			~mpcPitches = msg[1..16].collect(_.asInteger);
			~mpcShades  = msg[17..32].collect { |x| x.asInteger.clip(0, 3) };
			~mpcPaint.value;
		};
		if (msg.size > 34) {
			var at = 34;
			~mpcCps = msg[33].max(0.1);
			~mpcLayers = 8.collect {
				var count = (msg[at] ? 0).asInteger, pcs = msg[at + 1 .. at + count].collect(_.asInteger);
				at = at + 1 + count;
				if (count > 0) { pcs } { [] }
			};
		};
	}, '/mpc/harmony');

	OSCdef(\mpcKinetics, { |msg| ~mpcLevel = msg[1] }, '/mpc/kinetics');

	OSCdef(\mpcStrip, { |msg|
		var mode = msg[1].asInteger, seg = msg[2].asInteger.clip(0, 8);
		~mpcStripMode = mode;
		if (mode == 0) {
			fader !? { fader.stop };
			~mpcStripDot = nil;
			~mpcStripLevel = 9.collect { |i| if (i <= seg) { 127 } { 0 } };
			drawStrip.value;
		} {
			// a finger on the strip is ahead of Tidal's reading of it
			if (~mpcTouching.not) { dot.(seg) };
		};
	}, '/mpc/strip');

	drawValues.value;

	"====> MPC Studio: pads, blends, pressure, banks, strip and the four values ready (pads \"harp\" in Tidal).".postln;
};
)
