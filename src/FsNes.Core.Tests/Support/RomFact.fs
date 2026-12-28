namespace FsNes.Core.Tests.Support

open System
open System.IO
open Xunit

// ROM が無いときに Passed でなく Skipped と数えさせる。xUnit 2 は実行中に Skip できないので、属性を作る時点で決める。
// CI が取ってくる ROM（.github/scripts/ci/test-roms.fs）は、CI では Skip にせず、開けずに落とす。
module RomPresence =

    let isCi () =
        Environment.GetEnvironmentVariable "GITHUB_ACTIONS" = "true"

    /// ROM の置き場（TestRomPaths.romsDir）からの相対パス。envVar（"" なら見ない）が立っていればそちらを使う。
    let resolve (envVar: string) (relPath: string) : string =
        let fromEnv =
            if envVar = "" then
                ""
            else
                match Environment.GetEnvironmentVariable envVar with
                | null -> ""
                | p -> p

        if fromEnv = "" then TestRomPaths.rom relPath else fromEnv

    /// Skip の理由。null なら走らせる。
    let skipReason (fetched: bool) (path: string) : string | null =
        if File.Exists path then
            null
        elif fetched && isCi () then
            null
        elif fetched then
            $"ROM 未配置: {path}（dotnet fsi .github/scripts/ci/fetch-test-roms.fsx --suite full）"
        else
            $"ROM 未配置: {path}（CI は取ってこない ROM）"

/// ROM が無ければ Skipped。fetched = false は CI が取ってこない ROM（市販 ROM など）で、CI でも Skipped にする。
type RomFactAttribute(relPath: string, fetched: bool, envVar: string) as this =
    inherit FactAttribute()

    do this.Skip <- RomPresence.skipReason fetched (RomPresence.resolve envVar relPath)

    new(relPath: string) = RomFactAttribute(relPath, true, "")
