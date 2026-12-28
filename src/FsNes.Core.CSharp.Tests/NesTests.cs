using System.Runtime.InteropServices;
using System.Security.Cryptography;
using FsNes.CSharp;
using FsNes.Core.Emulator;
using Xunit;

namespace FsNes.Core.CSharp.Tests;

public class NesTests
{
    static byte[] Nestest()
    {
        var dir = new DirectoryInfo(AppContext.BaseDirectory);
        while (dir is not null && !File.Exists(Path.Combine(dir.FullName, "FsNes.Core.slnx")))
            dir = dir.Parent;
        Assert.NotNull(dir);
        return File.ReadAllBytes(Path.Combine(dir.FullName, "samples", "test-roms", "nestest.nes"));
    }

    static string Hash(ReadOnlySpan<uint> frame) => Convert.ToHexString(SHA256.HashData(MemoryMarshal.AsBytes(frame)));

    static Nes Run(Nes nes, int frames)
    {
        for (var i = 0; i < frames; i++)
        {
            nes.SetInput(0, i % 60 < 5 ? Buttons.Start : Buttons.None);
            nes.RunFrame();
        }
        return nes;
    }

    [Fact]
    public void 読んで回すと_直に呼んだときと同じ画と音になる()
    {
        var nes = Run(Nes.Load(Nestest()), 120);

        var direct = NesEmulator.LoadRomBytes(Nestest()).ResultValue;
        var emu = (IEmulator)direct;
        for (var i = 0; i < 120; i++)
        {
            emu.SetInput(0, (byte)(i % 60 < 5 ? 0x08 : 0));
            emu.RunFrame();
        }

        Assert.Equal(Nes.FrameWidth * Nes.FrameHeight, nes.Frame.Length);
        Assert.Equal(Hash(emu.FrameBuffer), Hash(nes.Frame));
        Assert.Equal(emu.DrainAudio(), nes.DrainAudio());
    }

    [Fact]
    public void TryLoad_が_true_なら_null_の確かめなしで使える()
    {
        Assert.True(Nes.TryLoad(Nestest(), out var nes, out var error));
        Assert.Equal(RomError.None, error);
        nes.RunFrame();
        Assert.Equal(Nes.FrameWidth * Nes.FrameHeight, nes.Frame.Length);
    }

    [Fact]
    public void 読めない_ROM_は_TryLoad_が理由を返し_Load_が例外を投げる()
    {
        Assert.False(Nes.TryLoad([1, 2], out var nes, out var error));
        Assert.Null(nes);
        Assert.Equal(RomError.TooSmall, error);

        var thrown = Assert.Throws<RomLoadException>(() => Nes.Load([1, 2]));
        Assert.Equal(RomError.TooSmall, thrown.Error);
    }

    [Fact]
    public void セーブを戻すと_同じ続きになる()
    {
        var nes = Run(Nes.Load(Nestest()), 60);
        var saved = nes.SaveState();
        var after = Hash(Run(nes, 30).Frame);

        Assert.True(nes.TryLoadState(saved));
        Assert.Equal(after, Hash(Run(nes, 30).Frame));
    }

    [Fact]
    public void 壊れたセーブは_TryLoadState_が断って状態を変えない()
    {
        var nes = Run(Nes.Load(Nestest()), 30);
        var before = nes.SaveState();

        Assert.False(nes.TryLoadState([1, 2, 3]));
        Assert.Equal(before, nes.SaveState());
        Assert.ThrowsAny<Exception>(() => nes.LoadState([1, 2, 3]));
    }

    [Fact]
    public void 電池の無い_ROM_は_TryGetBattery_が_false()
    {
        var nes = Nes.Load(Nestest());
        Assert.False(nes.TryGetBattery(out var data));
        Assert.Null(data);
    }

    [Fact]
    public void パドルの口は挿したものが読める()
    {
        var nes = Nes.Load(Nestest());
        Assert.Equal(PaddlePort.None, nes.Paddle);
        nes.Paddle = PaddlePort.FamicomExpansion;
        Assert.Equal(PaddlePort.FamicomExpansion, nes.Paddle);
    }
}
