# Using FsNes.Core

This page covers the parts of the API that the [README](../README.md) only mentions. Start with the README's Quick start.

## Namespaces

| Namespace | What's in it |
| --- | --- |
| `FsNes.Core` | The interfaces: `IEmulator`, `ISaveState`, `IBatterySave` and the rest |
| `FsNes.Core.Emulator` | `NesEmulator` |
| `FsNes.Core.Cartridge` | Load errors: `INes.INesError`, `NsfError` |
| `FsNes.Core.Input` | Buttons (`NesButton`) |
| `FsNes.Core.Bus` | Cheats (`Cheat`, `CheatCode`) |
| `FsNes.CSharp` | The C#-friendly API (`Nes`, `Buttons`, `RomLoadException`) |
| `FsNes.Core.Ppu.Palette` | Palettes (`nesColors`, `toAbgr`) |

## What `NesEmulator` implements

One object does everything. Cast it to the interface you need.

| Interface | What it does |
| --- | --- |
| `IEmulator` | Run frames, set input, read the picture and the sound |
| `ISaveState` | Save and load the whole machine |
| `IBatterySave` | Read and write the cartridge's battery RAM |
| `ISoftReset` | Press the reset button |
| `IExpansionInput` | Peripherals on the expansion port |
| `IAudibleChannels` | Choose which sound channels play (`AudibleMask`) |
| `IAudioStems` | Get each channel's sound on its own |
| `ISystemPaletteOrder` | Put red in the low byte (`RedInLowByte`) |
| `ISystemPalette` | Replace the 64-colour palette (`SystemPalette`) |

- `ISystemPalette.SystemPalette` takes exactly 64 colours. Any other length throws.
- `ISoftReset.SoftReset()` on an NSF starts the current song again from the top.
- `IAudioStems`: set `StemsEnabled` to `true`, and `DrainAudioStems()` returns two arrays: the mix, and the channels on their own. The second array holds 5 values per sample, in this order: pulse 1, pulse 2, triangle, noise, DMC. It is empty while `StemsEnabled` is `false`. Expansion audio is in the mix only.

## Input

`SetInput(player, buttons)` takes player `0` or `1`. Any other player number does nothing. The button bits are in the README.

`IExpansionInput` handles everything other than the standard controllers:

| Member | Peripheral |
| --- | --- |
| `ZapperAttached`, `SetZapper(x, y, trigger)` | Zapper |
| `PaddleAttached`, `SetPaddle(x, button)` | Arkanoid paddle |
| `FamilyKeyboardAttached`, `SetFamilyKeys(pressed)` | Family BASIC keyboard |
| `SetHyperShot(player, run, jump)` | Hyper Shot |
| `SetOekaTablet(x, y, touch, click)` | Oeka Kids tablet |
| `SetMicrophone(held)` | Microphone on the Famicom's controller 2 |

If a NES 2.0 header names the Zapper, the paddle or the keyboard, loading the ROM attaches it for you. A few known games, such as Duck Hunt, get their peripheral even without that header.

## Save states

- `ISaveState.LoadState` takes bytes and throws if the data is bad.
- `SaveStateDto()`, `LoadStateDto` and `TryLoadStateDto` save and load the state as a typed value instead of bytes. `LoadStateDto` throws if the data is bad; `TryLoadStateDto` returns a `Result`.
- `SaveStateDtoReusing(prev)` writes into the arrays of an earlier state where it can. Use it when you save every frame, and don't use `prev` afterwards.
- `SaveStateDto.FormatVersion` is the save-state format version. Most states are 24. States that need extra data use a higher number: 25 for VRC6, 26 and 27 for MMC5, 28 for Sunsoft 5B. All of 24 to 28 load; any other version is an error.
- A state also has to come from the same ROM. Loading it into another ROM is an error.
- States move between .NET and the Fable build. CI (`fable-parity`) runs nestest for 300 frames, saves on one side, loads on the other, and checks that the next 60 frames match, in both directions. Other games are not part of that check.

## Battery saves

`BatterySave.savPath romPath` gives the usual place for a battery save: the ROM's folder, with the extension changed to `.sav`. `IBatterySave.TrySaveBattery` and `TryLoadBattery` give you the bytes. Load them before the first `RunFrame`, because some games read the save as they start. Writing the file is up to you.

## Cheats

`NesEmulator.SetCheats(codes: Bus.CheatCode[])` turns cheats on. An empty array turns them off.

`Cheat` in `FsNes.Core.Bus` makes the codes. Each function returns a `Result`:

- `Cheat.decodeGameGenie` takes a Game Genie code of 6 or 8 letters.
- `Cheat.decodeRaw` takes `address:value` in hex.
- `Cheat.parse` takes either one.

## Idle skip (.NET only)

`IdleSkip` is on by default. It fast-forwards loops where the game only waits for the next frame. The benchmark's `--no-idle-skip` turns it off.

## What Fable leaves out

`LoadRom`, `IdleSkip` and `LastSteps` are not compiled under Fable. Use `LoadRomBytes` there. The `FsNes.CSharp` namespace is .NET only too.

## Benchmarks and parity

- Benchmarks: see [`tools/bench/README.md`](../tools/bench/README.md).
- JavaScript benchmark:

```sh
dotnet fable tools/fable-parity -o tools/fable-parity/build --noCache
node tools/fable-parity/build/BenchJs.js
```

- The same .NET vs JavaScript check that CI runs: `dotnet fsi tools/fable-parity/run-parity.fsx`.

## Test ROMs

The repo holds no ROMs. Fetch them with:

```sh
dotnet fsi .github/scripts/ci/fetch-test-roms.fsx --suite nestest   # or --suite full
```

[`docs/nes-accuracy-tests.md`](nes-accuracy-tests.md) lists which CI test covers each of the 156 TASVideos ROMs.
