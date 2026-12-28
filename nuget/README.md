# FsNes.Core

A blazing fast, accurate NES / Famicom emulator core written in F#.

## Why FsNes.Core

- **Blazing fast**: about **45 µs per frame** while playing World 1-1 of *Super Mario Bros.* (.NET 11 JIT, core only, no drawing to a screen). That is about **22,000 frames per second**, or **370 times** the 60 fps a game needs. How it was measured is in the README on GitHub (link below).
- **Accurate**: passes all 156 TASVideos accuracy tests, all 147 AccuracyCoin items and all 40 Holy Mapperel ROMs.
- **Easy to build on**: hook up video, sound and input, and you have your own NES emulator.
- **Build tools too**: debuggers, a piano keyboard that lights up with the music, and more can be built on the core.
- **Plays NES music files**: load an `.nsf` file (music taken from a NES / Famicom game) with `LoadNsf` and listen to it on its own.
- **Pure F#**: no native dependencies. Runs on .NET 11 (JIT / NativeAOT) and in the browser via Fable.
- **Works from C#**: a C#-friendly API is in the same package.
- **Runs in RetroArch**: the same core also builds as a native libretro core with .NET NativeAOT. That core is not in this package; the README on GitHub shows how to build it.
- **Used in a real emulator**: it is the core of a playable emulator with online play and spectating.

## Quick start (C#)

No game ROMs are included. Bring your own.

You don't need to deal with F# types such as `Result` and `Option`.

```csharp
using FsNes.CSharp;

if (!Nes.TryLoad(File.ReadAllBytes("game.nes"), out var nes, out var error))
{
    Console.WriteLine(error);
    return;
}
nes.SetInput(0, Buttons.Start);
nes.RunFrame();
var pixels = nes.Frame;           // 256 x 240
var samples = nes.DrainAudio();   // mono, 44100 Hz
```

## Quick start (F#)

```fsharp
open FsNes.Core
open FsNes.Core.Emulator

match NesEmulator.LoadRom "game.nes" with   // or NesEmulator.LoadRomBytes bytes
| Ok emu ->
    let e = emu :> IEmulator
    e.SetInput(0, 0b0000_1000uy)   // player 1 holds Start
    e.RunFrame()
    let pixels: uint32[] = e.FrameBuffer      // 256 x 240
    let samples: int16[] = e.DrainAudio()     // mono, 44100 Hz
    ()
| Error err -> printfn "%A" err               // e.g. UnsupportedMapper 30
```

- **Input**: `SetInput(player, buttons)` takes player `0` (1P) or `1` (2P). One bit per button: bit 0 A, 1 B, 2 Select, 3 Start, 4 Up, 5 Down, 6 Left, 7 Right.
- **Picture**: `FrameBuffer` is 256 × 240 `uint32`, row by row from the top left (`0xAARRGGBB` with the default palette).
- **Sound**: `DrainAudio()` returns the samples since the last call: mono `int16` at 44100 Hz. It holds up to 8192 samples (about 11 frames) and drops the oldest when full, so call it every frame.
- **Loading**: `LoadRom path` (.NET only), `LoadRomBytes bytes` and `LoadNsf bytes` return a `Result`.

Save states, battery saves, soft reset and peripherals are separate interfaces on the same object: `ISaveState`, `IBatterySave`, `ISoftReset`, `IExpansionInput`.

## JavaScript (Fable)

This package carries the F# sources under `fable/`, so Fable can compile it to JavaScript with your front end. Load ROMs with `LoadRomBytes` (`LoadRom` is not compiled under Fable).

Set `<Nullable>disable</Nullable>` in your project, because save states under Fable clash with nullness checks. Build with `--noCache`: without it, Fable's cache has hung the build for us.

FsNes.Core runs in the browser thanks to [Fable](https://fable.io/).

## What's in the package

- Targets `net11.0`. Depends only on FSharp.Core and Thoth.Json.
- CPU (official and unofficial opcodes), PPU, all five APU channels, expansion audio (VRC6, VRC7, Namco 163, Sunsoft 5B, MMC5).
- 67 mappers plus NSF, iNES and NES 2.0 headers, IPS / BPS patches.
- Save states, battery saves, Game Genie codes, Zapper and other peripherals.

## Links

- Source, full test results and benchmarks: https://github.com/zecl/FsNes.Core
- Usage guide: https://github.com/zecl/FsNes.Core/blob/main/docs/usage.md
- Specs behind the implementation: https://github.com/zecl/FsNes.Core/blob/main/docs/sources.md

## License

MIT
