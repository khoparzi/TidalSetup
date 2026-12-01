:{
let hueTarget = Target {
        oName = "hue",          -- A friendly name for the target (only used in error messages)
        oAddress = "localhost", -- The target's network address, normally "localhost"
        oPort = 4000,           -- The network port the target is listening on
        oLatency = 0.2,         -- Additional delay, to smooth out network jitter/get things in sync
        oSchedule = Live,       -- The scheduling method
        oWindow = Nothing,      -- Not yet used
        oHandshake = False,     -- SuperDirt specific
        oBusPort = Nothing      -- Also SuperDirt specific
        }
    hueOSC = [
        OSC "/hue/{light}/set" $ ArgList [
            ("x", Just $ VF (-1)),
            ("y", Just $ VF (-1)),
            ("brightness", Just $ VF (-1)),
            ("duration", Just $ VF (-1))
            ],
        OSC "/hue/{light}/on" $ ArgList [
            ("on", Nothing),
            ("duration", Just $ VF (-1))
            ]
        ]
    brightness = pF "brightness"
    light = pS "light"
    x = pF "x"
    y = pF "y"
    duration = pI "duration"
    on = pI "on"
    superdirtOscMap = (superdirtTarget {oLatency = 0.1, oAddress = "127.0.0.1", oPort = 57120}, [superdirtShape])
    hueMap = (hueTarget, hueOSC)
    -- oscmap = [(hueTarget {oPort = 8080}, hueOSC), (superdirtTarget {oLatency = 0.1}, [superdirtShape])]
    oscmap = [superdirtOscMap, hueMap]
    -- oscmap = [superdirtOscMap]
:}
