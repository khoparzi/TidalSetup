(// With minimal samples, four orbits
    s.options.sampleRate = 44100;
    s.options.numBuffers = 1024 * 256;
    s.options.memSize = 8192 * 32;
    s.options.maxNodes = 1024 * 32;
    s.options.numInputBusChannels = 0;
    s.options.numOutputBusChannels = 2;
    s.latency = 0.3;
    currentEnvironment.put(\masteringCheck, "NOMASTERING".getenv);
    currentEnvironment.put(\setupPath, "/Users/khoparzi/Dev/TidalSetup/");
    currentEnvironment.put(\samplesPath, "/Users/khoparzi/Music/Samples/");
    currentEnvironment.put(\batteryPath, "/Users/Shared/Battery 4 Factory Library/Samples/Drums/");
    (~setupPath++"/SCModules/BasicSuperDirt.scd").load();
    (~setupPath++"/SCModules/OSCDefs.scd").load();
    if (~masteringCheck.notNil) {
        "StageMaster disabled".postln;
    } {
        if (~masteringCheck!=1) {
            (~setupPath++"/SCModules/StageMaster.scd").load();
        }{("StageMaster switched off").postln;};
    };
    // (~setupPath++"VSTLoader.scd").load(); // Temporary VST loader
);

// (
// s.options.outDevice = "Loopback Audio";
// s.options.outDevice = "Macbook Air Speakers";
// s.reboot;
// )

// m = NetAddr("127.0.0.1", 57120); // loopback
// m.sendMsg("/sampleInfo", "");

// (type:\dirt, dirt: ~dirt, s: \bd, n: 0).play;
