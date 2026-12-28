using FsNes.CSharp;
using Silk.NET.Maths;
using Silk.NET.OpenGL;

namespace FsNes.Sample.CSharp;

/// <summary>NES の 1 画面を、縦横の比を保って窓いっぱいに出す</summary>
sealed class Screen : IDisposable
{
    readonly GL gl;
    readonly uint texture;
    readonly uint framebuffer;

    public unsafe Screen(GL gl)
    {
        this.gl = gl;
        texture = gl.GenTexture();
        gl.BindTexture(TextureTarget.Texture2D, texture);
        gl.TexImage2D(TextureTarget.Texture2D, 0, InternalFormat.Rgba8, (uint)Nes.FrameWidth, (uint)Nes.FrameHeight, 0,
            PixelFormat.Bgra, PixelType.UnsignedByte, null);

        framebuffer = gl.GenFramebuffer();
        gl.BindFramebuffer(FramebufferTarget.ReadFramebuffer, framebuffer);
        gl.FramebufferTexture2D(FramebufferTarget.ReadFramebuffer, FramebufferAttachment.ColorAttachment0,
            TextureTarget.Texture2D, texture, 0);
    }

    public void Draw(ReadOnlySpan<uint> frame, Vector2D<int> size)
    {
        gl.BindTexture(TextureTarget.Texture2D, texture);
        gl.TexSubImage2D(TextureTarget.Texture2D, 0, 0, 0, (uint)Nes.FrameWidth, (uint)Nes.FrameHeight,
            PixelFormat.Bgra, PixelType.UnsignedByte, frame);

        gl.BindFramebuffer(FramebufferTarget.DrawFramebuffer, 0);
        gl.ClearColor(0, 0, 0, 1);
        gl.Clear(ClearBufferMask.ColorBufferBit);

        var scale = Math.Min((float)size.X / Nes.FrameWidth, (float)size.Y / Nes.FrameHeight);
        var width = (int)(Nes.FrameWidth * scale);
        var height = (int)(Nes.FrameHeight * scale);
        var left = (size.X - width) / 2;
        var bottom = (size.Y - height) / 2;

        // NES の 1 行目は上、OpenGL の 1 行目は下なので、縦だけ逆さに写す
        gl.BindFramebuffer(FramebufferTarget.ReadFramebuffer, framebuffer);
        gl.BlitFramebuffer(0, 0, Nes.FrameWidth, Nes.FrameHeight, left, bottom + height, left + width, bottom,
            ClearBufferMask.ColorBufferBit, BlitFramebufferFilter.Nearest);
    }

    public void Dispose()
    {
        gl.DeleteFramebuffer(framebuffer);
        gl.DeleteTexture(texture);
        gl.Dispose();
    }
}
