module FsNes.Core.Tests.SmokeTests

open Xunit
open FsNes.Core

[<Fact>]
let ``IEmulator インターフェースが定義されている`` () =
    let ty = typeof<IEmulator>
    Assert.NotNull(ty)
