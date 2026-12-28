using System.Text;
using FsNes.CSharp;
using FsNes.Sample.CSharp;
using Silk.NET.Input;
using Silk.NET.Maths;
using Silk.NET.OpenGL;
using Silk.NET.Windowing;

Console.OutputEncoding = Encoding.UTF8;

if (args.Length != 1)
{
    Console.Error.WriteLine("遊ぶ ROM（.nes）を 1 つ渡してください。");
    Console.Error.WriteLine("例: dotnet run --project samples/FsNes.Sample.CSharp -c Release -- C:/roms/game.nes");
    return 1;
}

byte[] rom;
try
{
    rom = File.ReadAllBytes(args[0]);
}
catch (Exception e) when (e is IOException or UnauthorizedAccessException or ArgumentException or NotSupportedException)
{
    Console.Error.WriteLine($"ROM を開けませんでした: {args[0]}");
    Console.Error.WriteLine(e.Message);
    return 1;
}

if (!Nes.TryLoad(rom, out var nes, out var error))
{
    Console.Error.WriteLine($"この ROM は動かせません: {Describe(error)}");
    return 1;
}

(Key Key, Buttons Button)[] keyMap =
[
    (Key.X, Buttons.A),
    (Key.Z, Buttons.B),
    (Key.ShiftRight, Buttons.Select),
    (Key.Enter, Buttons.Start),
    (Key.Up, Buttons.Up),
    (Key.Down, Buttons.Down),
    (Key.Left, Buttons.Left),
    (Key.Right, Buttons.Right),
];

const double FrameSeconds = 1 / 60.0988;

using var window = Window.Create(WindowOptions.Default with
{
    Title = "FsNes.Core C# sample",
    Size = new Vector2D<int>(Nes.FrameWidth * 3, Nes.FrameHeight * 3),
    API = new GraphicsAPI(ContextAPI.OpenGL, new APIVersion(3, 3)),
    VSync = true,
});

Screen? screen = null;
Speaker? speaker = null;
IKeyboard? keyboard = null;
var behind = 0.0;

window.Load += () =>
{
    screen = new Screen(GL.GetApi(window));
    speaker = Speaker.TryOpen(nes.SampleRate);
    keyboard = window.CreateInput().Keyboards.FirstOrDefault();

    if (speaker is null)
        Console.Error.WriteLine("音の出口が見つからないので、音なしで動かします。");
};

window.Update += elapsed =>
{
    if (keyboard is not null)
    {
        if (keyboard.IsKeyPressed(Key.Escape))
        {
            window.Close();
            return;
        }

        var held = Buttons.None;
        foreach (var (key, button) in keyMap)
            if (keyboard.IsKeyPressed(key))
                held |= button;
        nes.SetInput(0, held);
    }

    if (speaker is not null)
    {
        // 音が切れない分だけ先に回す。速さは音の出口に合う
        while (speaker.ReclaimBuffers())
        {
            nes.RunFrame();
            speaker.Play(nes.DrainAudio());
        }
        return;
    }

    behind = Math.Min(behind + elapsed, FrameSeconds * 4);
    while (behind >= FrameSeconds)
    {
        nes.RunFrame();
        nes.DrainAudio();
        behind -= FrameSeconds;
    }
};

window.Render += _ => screen?.Draw(nes.Frame, window.FramebufferSize);

window.Closing += () =>
{
    speaker?.Dispose();
    screen?.Dispose();
};

window.Run();
return 0;

static string Describe(RomError error) => error switch
{
    RomError.TooSmall => "ファイルが小さすぎます。途中で切れているかもしれません",
    RomError.BadMagic => "NES の ROM（iNES 形式）ではありません",
    RomError.UnsupportedMapper => "このカートリッジの種類（マッパー）には対応していません",
    RomError.UnsupportedFormat => "この ROM の形式には対応していません",
    RomError.EmptyPrgRom => "プログラムの中身が入っていません",
    RomError.ChrRomRequired => "絵のデータ（CHR ROM）が入っていません",
    _ => error.ToString(),
};
