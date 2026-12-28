module FsNes.Core.Tests.Support.TestMachine

open FsNes.Core.Emulator

/// 1 命令進める。エラーのときは machine をそのまま返す。
let stepOnce (machine: NesMachine) : NesMachine =
    match NesMachine.step machine with
    | Ok m -> m
    | Error _ -> machine

/// ネームテーブル $2000-$23BF（30 行 × 32 列）を文字列にする。タイル番号が ASCII の ROM 用で、印字できない番号は空白にする。
let decodeScreen (machine: NesMachine) : string =
    let bus = NesMachine.ppuBus machine
    let sb = System.Text.StringBuilder()

    for row in 0..29 do
        for col in 0..31 do
            let tile = bus.Read(0x2000us + uint16 (row * 32 + col))
            let c = if tile >= 0x20uy && tile < 0x7Fuy then char tile else ' '
            sb.Append(c) |> ignore

        sb.Append('\n') |> ignore

    sb.ToString()
