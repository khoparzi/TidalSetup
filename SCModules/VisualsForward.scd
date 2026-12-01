(
	{
        // can be set while starting sclang with VIS_ADDR="127.0.0.1" sclang. Is automatically set by the neovim plugin
        ~visAddr = "VIS_ADDR".getenv ? "127.0.0.1";
        ~visPort = "VIS_PORT".getenv ? "3333";
        "Visuals OSC to: ".post + ~visAddr.post; " on port ".post; ~visPort.post;
	}.defer;
	{var visAddr = NetAddr.new(~visAddr, 3333);
	"\n\nConnecting to Visuals".postln;
	// Hydra Forwarding
	OSCFunc({ |msg, time, tidalAddr|
		var latency = time - Main.elapsedTime;
		msg = msg ++ ["time", time, "latency", latency];
		//msg.postln;
		visAddr.sendBundle(latency, msg)
	}, '/dirt/play').fix;}.defer(1);
	SynthDef(\dummy, { |out, sustain = 1, speed = 1, begin = 0, end = 1, pan, accelerate, offset, rate, phase|
		var sound;
		sound = DC.ar(0);
		Out.ar(out, DirtPan.ar(sound, ~dirt.numChannels, pan))
	}).add;
	SynthDef(\vis, { |out, sustain = 1, speed = 1, begin = 0, end = 1, pan, accelerate, offset, rate, phase|
		var sound;
		sound = DC.ar(0);
		Out.ar(out, DirtPan.ar(sound, ~dirt.numChannels, pan))
	}).add;
)
