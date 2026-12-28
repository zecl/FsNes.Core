module FsNes.Core.Tests.Support.BlarggApuRunner

let apuTestRomPath (filename: string) =
    TestRomPaths.romPath "apu_test" filename

let apuMixerRomPath (filename: string) =
    TestRomPaths.romPath "apu_mixer" filename

let apuResetRomPath (filename: string) =
    TestRomPaths.romPath "apu_reset" filename

let run (filename: string) (maxSteps: int) : BlarggPpuRunner.BlarggRunResult =
    BlarggPpuRunner.run (apuTestRomPath filename) maxSteps

let runMixer (filename: string) (maxSteps: int) : BlarggPpuRunner.BlarggRunResult =
    BlarggPpuRunner.run (apuMixerRomPath filename) maxSteps

let runReset (filename: string) (maxSteps: int) : BlarggPpuRunner.BlarggRunResult =
    BlarggPpuRunner.runWithReset (apuResetRomPath filename) maxSteps
