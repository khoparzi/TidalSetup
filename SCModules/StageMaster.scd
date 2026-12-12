(
    OSCdef.new(\enableMastering, {
	    arg msg;
		if (msg[1] == 1, {
		  StageMaster.activate(numChannels: 2, compThreshold: 0.7, limiterLevel: 1.0, highEndDb: 3.0);
		});
	}, '/enableMastering', nil, 57120);

	OSCdef.new(\disableMastering, {
	    arg msg;
		if (msg[1] == 1, {
		  StageMaster.deactivate;
		});
	}, '/disableMastering', nil, 57120);

	OSCdef.new(\masteringControls, {
	    arg msg;
		if (msg[1] == 1, {
		  StageMaster.controls;
		});
	}, '/masteringControls', nil, 57120);
)
