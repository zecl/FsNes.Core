using Silk.NET.OpenAL;

namespace FsNes.Sample.CSharp;

/// <summary>1 コマぶんの音を順に並べて鳴らす</summary>
sealed unsafe class Speaker : IDisposable
{
    const int BufferCount = 5;

    readonly ALContext alc;
    readonly AL al;
    readonly Device* device;
    readonly Context* context;
    readonly uint source;
    readonly Queue<uint> free;
    readonly int sampleRate;

    Speaker(ALContext alc, AL al, Device* device, Context* context, int sampleRate)
    {
        this.alc = alc;
        this.al = al;
        this.device = device;
        this.context = context;
        this.sampleRate = sampleRate;
        source = al.GenSource();
        free = new Queue<uint>(al.GenBuffers(BufferCount));
    }

    /// <summary>音の出口を開く。無ければ null</summary>
    public static Speaker? TryOpen(int sampleRate)
    {
        var alc = ALContext.GetApi(true);
        var device = alc.OpenDevice("");
        if (device is null)
        {
            alc.Dispose();
            return null;
        }

        var context = alc.CreateContext(device, null);
        if (context is null || !alc.MakeContextCurrent(context))
        {
            if (context is not null)
                alc.DestroyContext(context);
            alc.CloseDevice(device);
            alc.Dispose();
            return null;
        }

        return new Speaker(alc, AL.GetApi(true), device, context, sampleRate);
    }

    /// <summary>鳴らし終えたバッファを回収し、次の 1 コマを積めるかを返す</summary>
    public bool ReclaimBuffers()
    {
        al.GetSourceProperty(source, GetSourceInteger.BuffersProcessed, out var played);
        if (played > 0)
        {
            var done = new uint[played];
            al.SourceUnqueueBuffers(source, done);
            foreach (var buffer in done)
                free.Enqueue(buffer);
        }
        return free.Count > 0;
    }

    public void Play(short[] samples)
    {
        if (samples.Length == 0 || !free.TryDequeue(out var buffer))
            return;

        al.BufferData(buffer, BufferFormat.Mono16, samples, sampleRate);
        al.SourceQueueBuffers(source, [buffer]);

        al.GetSourceProperty(source, GetSourceInteger.SourceState, out var state);
        if ((SourceState)state != SourceState.Playing)
            al.SourcePlay(source);
    }

    public void Dispose()
    {
        al.SourceStop(source);
        ReclaimBuffers();
        al.DeleteSource(source);
        while (free.TryDequeue(out var buffer))
            al.DeleteBuffer(buffer);
        alc.MakeContextCurrent(null);
        alc.DestroyContext(context);
        alc.CloseDevice(device);
        al.Dispose();
        alc.Dispose();
    }
}
