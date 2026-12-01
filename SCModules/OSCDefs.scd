(
	OSCdef.new(\loadVis, {
		arg msg;
		msg[0].postln; msg[1].postln;
		(~setupPath++"/SCModules/VisualsForward.scd").load();
		// (~setupPath++"/SCModules/TidalVis.scd").load();
		//~visCAddr = NetAddr.new(~visAddr, 3335);
		}, '/loadVis', nil, 57120);

	OSCdef.new(\exit, {
		s.quit;
		}, '/exit', nil, 57120);
	OSCdef.new(\reboot, {
		s.reboot;
		}, '/reboot', nil, 57120);
	OSCdef.new(\record, {
		s.record;
		}, '/record', nil, 57120);
	OSCdef.new(\stoprecord, {
		s.stopRecording;
		}, '/stoprecord', nil, 57120);

	// All the sample loading
	OSCdef.new(\loadBank, {
		arg msg;
		// msg[0] ++ ":" ++ msg[1].postln;
		case
			{msg[1].asString == "extras"} {
				"\n\nExtra superdirt".postln; ~dirt.loadSoundFiles(~samplesPath++"/extra-superdirt-samples/*");
			}
			{msg[1].asString == "khoparzi"} {
				"\n\nMy custom samples folder".postln;
				~dirt.loadSoundFiles(~samplesPath++"/smalldirt/*");
			}
			{msg[1].asString == "smalldirt"} {
				"\n\nMy custom samples folder".postln;
				~dirt.loadSoundFiles(~samplesPath++"/smalldirt/*");
			}
			{msg[1].asString == "batteryBass"} {
				"\n\nSamples from battery folder".postln;
				~dirt.loadSoundFiles(~batteryPath++"One Shots/Synth Note/*");
			}
			{msg[1].asString == "superdirt"} {
				"\n\nSamples in superdirt folder".postln;
				~dirt.loadSoundFiles(~samplesPath++"/superdirt/*");
			}
			{msg[1].asString == "cyberbass"} {
				"\n\nSamples in cyberbass folder".postln;
				~dirt.loadSoundFiles(~samplesPath++"/cyberbass/*");
			}
			{msg[1].asString == "oneshots"} {
				~dirt.loadSoundFileFolder(~samplesPath++"/superdirt/oneshots", \oneshots);
			}
			{msg[1].asString == "loops"} {
				"\n\nSamples in loops folder".postln;
				(~setupPath++"/SCModules/Loops.scd").load();
			}
			{msg[1].asString == "rach"} {
				"\n\nRachmiel loops".postln; ~dirt.loadSoundFileFolder(~samplesPath++"/Loops/rachMiel/", \rach);
			}
			{msg[1].asString == "breaks"} {
				(~setupPath++"/SCModules/BreaksSamples.scd").load();
			}
			{msg[1].asString == "bt"} {
				(~setupPath++"/SCModules/BreakTweaker.scd").load();
			}
			{msg[1].asString == "iris"} {
				(~setupPath++"/SCModules/Iris.scd").load();
			}
			{msg[1].asString == "scw"} {
				(~setupPath++"/SCModules/SingleCycleWaveforms.scd").load();
			}
			{msg[1].asString == "afro"} {
				(~setupPath++"/SCModules/Afro.scd").load();
			}
			{msg[1].asString == "voxs"} {
				(~setupPath++"/SCModules/Voxs.scd").load();
			}
			{msg[1].asString == "maschine"} {
				(~setupPath++"/SCModules/MaschineSamples.scd").load();
			}
			{msg[1].asString == "freemaschine"} {
				// To free samples from Maschine
				~dirt.freeSoundFiles([\abst, \buzzcut, \waxdoc, \allme, \aye, \backwhen, \battleg, \beatboard, \beben, \calizone, \charge, \conant, \dubr, \ghettot, \imperial, \jukeit, \realblue])
			}
			{msg[1].asString == "collab"} {
				"\n\nSamples from collabs".postln;
				~dirt.loadSoundFiles(~samplesPath++"/collab/*");
			}
			{msg[1].asString == "cringe"} {
				"\n\nSamples for cringing it out".postln;
				~dirt.loadSoundFiles(~samplesPath++"/cringe/*");
			}
			{msg[1].asString == "ignoto"} {
				"\n\n\nSamples for ignoto".postln;
				~dirt.loadSoundFiles(~samplesPath++"/ignoto/*");
			}
			{msg[1].asString == "supercontinent"} {
				"\n\nSamples for SuperContinent".postln;
				~dirt.loadSoundFiles(~samplesPath++"/supercontinent/*");
			}
			{msg[1].asString == "midiin"} {
				(~setupPath++"/SCModules/MidiIn.scd").load();
			}
			{msg[1].asString == "vstsynths"} {
				(~setupPath++"/ExternalModules/TidalVST/TidalVST.scd").load();
			}
			{msg[1].asString == "midiout"} {
				(~setupPath++"/SCModules/MidiOut.scd").load();
			}
			{msg[1].asString == "midilxr"} {
				(~setupPath++"/SCModules/LXR-02Midi.scd").load();
			}
			{msg[1].asString == "midilaunchpad"} {
				(~setupPath++"/SCModules/LaunchpadOut.scd").load();
			}
			{msg[1].asString == "linuxmidi"} {
				MIDIClient.init;
				MIDIClient.list;
				~midiOut = MIDIOut.newByName("Midi Through", "Midi Through Port-0");
				~dirt.soundLibrary.addMIDI(\nixmidi, ~midiOut);
			}
			{msg[1].asString == "synths"} {
				(~setupPath++"/SCModules/synthDef.scd").load();
			}
			{msg[1].asString == "misynths"} {
				(~setupPath++"/SCModules/mi-synthdef.scd").load();
			}
			{msg[1].asString == "isynths"} {
				(~setupPath++"/SCModules/IkedaSynths.scd").load();
			}
			{msg[1].asString == "ksynths"} {
				(~setupPath++"/SCModules/KeysSynths.scd").load();
			}
			{msg[1].asString == "dsynths"} {
				"\n\nDiego's synths".postln;
				(~setupPath++"ExternalModules/diegodorado-tidal-synths/loadAll.scd").load();
			}
			{msg[1].asString == "rsynths"} {
				currentEnvironment.put(\renickPath, ~setupPath++"/ExternalModules/tidal-playground/synths");
				(~setupPath++"/SCModules/RenickSynths.scd").load();
			}
			{msg[1].asString == "lsynths"} {
			    "Loading Loopier's synths".postln;
				(~setupPath++"/ExternalModules/loopier-synthdefs/synthdef-tidal.scd").load();
				(~setupPath++"/ExternalModules/loopier-synthdefs/synthdef-chant.scd").load();
				(~setupPath++"/ExternalModules/loopier-synthdefs/synthdef-oscillators.scd").load();
				(~setupPath++"/ExternalModules/loopier-synthdefs/synthdef-industrial.scd").load();
				//(~setupPath++"/ExternalModules/loopier-synthdefs/synthdef-wobble.scd").load();
			}
			{msg[1].asString == "drum-machines"} {
	    // add this to your superdirt startup
				~drumMachinesDir = Quarks.all.detect({ |x| x.name == "tidal-drum-machines" }).localPath;
				~dirt.loadSoundFiles(~drumMachinesDir +/+ "machines" +/+ "*" +/+ "*", namingFunction: { |x| x.basename.replace("-","")});
			}
		}, '/loadBank', nil, 57120);
		OSCdef.new(\loadFolders, {
			arg msg;
			~dirt.loadSoundFiles(msg[1].asString);
		}, '/loadFolders', nil, 57120);
		OSCdef.new(\loadFolder, {
			arg msg;
			var folderKey = msg[1].asString().split($\:);
			if (folderKey.size>1, {
				~dirt.loadSoundFileFolder(folderKey[0], folderKey[1].asSymbol);
				},
				{
				~dirt.loadSoundFileFolder(folderKey[0], folderKey.asSymbol);
			});
		}, '/loadFolder', nil, 57120);
		OSCdef.new(\freeBank, {
			arg msg;
			~dirt.freeSoundFiles([msg[1].asSymbol]);
			}, '/freeBank', nil, 57120);
		OSCdef.new(\startrms, {
			arg msg;
            // Run this to start sending the RMS OSC messages to SC.
            ~dirt.startSendRMS;
            // The bridge will be listening to OSC messages on port UDP 9130.
            b = NetAddr.new("127.0.0.1", 9130);
            // This is the RMS OSC handler, here we'll forward these messages to our bridge
            OSCFunc({ |msg|
            // Forward OSC message
                b.sendMsg("/rms", *msg);
         	}, "/rms");
			}, '/startrms', nil, 57120);
		OSCdef.new(\openscope, {
			arg msg;
			s.scope;
			s.freqscope;
			}, '/openscope', nil, 57120);
		OSCdef.new(\showsynths, {
			arg msg; var skipPrefixes = ["system_", "dirt_", "spectral-", "dj-"];
			// Show synths
            SynthDescLib.global.synthDescs.keysValuesDo({ |key, desc|
                var name = key.asString;
                var isInternal = desc.metadata.tryPerform(\at, \shouldNotSend) == true;
                var hasSkipPrefix = skipPrefixes.any({ |prefix| name.beginsWith(prefix) });

                if (isInternal.not and: { hasSkipPrefix.not }) {
                    key.postln;
                };
            });
			}, '/showsynths', nil, 57120);

		OSCdef.new(\showparamlist, {
    		arg msg;
            var desc = SynthDescLib.global.at(msg[1].asSymbol);

            if (desc.notNil) {
                msg[1].postln;
                desc.controls.do({ |ctrl|
                    if (ctrl.name != '?') {
                        ("  " ++ ctrl.name ++ ": " ++ ctrl.defaultValue).postln;
                    };
                });
            } {
                ("SynthDef '" ++ msg[1] ++ "' not found in SynthDescLib.").postln;
            };
		}, '/showparamlist', nil, 57120);

		OSCdef.new(\showparams, {
			arg msg; var skipPrefixes = ["system_", "dirt_", "spectral-", "dj-"];
			// Show arguments
    		var filtered = SynthDescLib.global.synthDescs.select({ |desc, key|
                var name = key.asString;
                var isInternal = desc.metadata.tryPerform(\at, \shouldNotSend) == true;
                var hasSkipPrefix = skipPrefixes.any({ |prefix| name.beginsWith(prefix) });

                isInternal.not and: { hasSkipPrefix.not };
            });

			// Show synths
            filtered.keys.asArray.sort.do({ |key|
                var desc = filtered[key];
                key.postln;

                desc.controls.do({ |ctrl|
                    // Skip internal/unnamed controls (like '?' used for internal routing)
                    if (ctrl.name != '?') {
                        ("  " ++ ctrl.name ++ ": " ++ ctrl.defaultValue).postln;
                    };
                });
            });
		}, '/showparams', nil, 57120);
		OSCdef.new(\sampleInfo, {
			arg msg;
			~dirt.postSampleInfo;
			}, '/sampleInfo', nil, 57120);
		OSCdef.new(\nosidechain, {
			arg msg;
			msg[1].postln;
			if (msg[1] == 1, {
			  ~d1.outBus = 0;
			  ~bus.free;
			  "\n\nNo Sidechain now".postln;
			});
			}, '/noside', nil, 57120);

		OSCdef.new(\sidechained, {
			arg msg;
			if (msg[1] == 1, {
    			// Sidechain d1 with d2
    			~sidechainBus = Bus.audio(s, numChannels:2);
    			~d1.outBus = ~sidechainBus;
    			(
    				Ndef(\d1side, {
    					var control = InBus.ar(~d2.dryBus, 2).sum;
    					var dirt = InBus.ar(~sidechainBus, 2);
    					~d1side = Compander.ar(dirt, control, thresh: 0.001, slopeBelow: 1.0,
    						slopeAbove: 0.651, clampTime: 0.05, relaxTime: 0.2)
    					}).play;
    				"\n\norbit 1 is now sidechained by orbit 2".postln;
    				)
            });
            /*
            arg msg;
			if (msg[1] == 1, {
    			// Sidechain d1 with d2
    			~sidechainBus = Bus.audio(s, numChannels:2);
    			~d1.outBus = ~sidechainBus;
    			(
    				Ndef(\d1side, {
    					var control = InBus.ar(~d2.dryBus, 2).sum;
    					var dirt = InBus.ar(~sidechainBus, 2);
    					~d1side = Compander.ar(dirt, control, thresh: 0.001, slopeBelow: 1.0,
    						slopeAbove: 0.651, clampTime: 0.05, relaxTime: 0.2)
    					}).play;
    				"\n\norbit 1 is now sidechained by orbit 2".postln;
    				)
            });
            */
			}, '/sidechained', nil, 57120);

/*        OSCdef.new(\sidethresh, {
	       arg msg;
	       // Named control
	       "\n\nCompressor threshold now".postln;
	       msg.post;
        }, '/sidethresh', 57120);*/

		OSCdef.new(\setsidechain, {
			arg msg;
			~bus = Bus.audio(s, numChannels:2);
			{
				if (msg.isNil == false,
					{ ~scChannel = msg },
					{ ~scChannel = 0; }
				)
			}.defer;
			}, '/setsidechain', nil, 57120);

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
