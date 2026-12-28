namespace FsNes.Core.Input

type HyperShotState =
    { P1Run: bool
      P1Jump: bool
      P2Run: bool
      P2Jump: bool
      EnableP1: bool
      EnableP2: bool
      Attached: bool }

module HyperShot =

    let initial: HyperShotState =
        { P1Run = false
          P1Jump = false
          P2Run = false
          P2Jump = false
          EnableP1 = true
          EnableP2 = true
          Attached = false }

    let attached: HyperShotState = { initial with Attached = true }

    let setInput (player: int) (run: bool) (jump: bool) (s: HyperShotState) : HyperShotState =
        match player with
        | 0 -> { s with P1Run = run; P1Jump = jump }
        | 1 -> { s with P2Run = run; P2Jump = jump }
        | _ -> invalidArg "player" (sprintf "ハイパーショットの player は 0 か 1（0=1P / 1=2P）: %d" player)

    let writeEnable (value: byte) (s: HyperShotState) : HyperShotState =
        { s with
            EnableP1 = (value &&& 0x02uy) = 0uy
            EnableP2 = (value &&& 0x04uy) = 0uy }

    let readBits (s: HyperShotState) : byte =
        if not s.Attached then
            0uy
        else

            let p1 =
                if s.EnableP1 then
                    (if s.P1Run then 0x02uy else 0uy) ||| (if s.P1Jump then 0x04uy else 0uy)
                else
                    0uy

            let p2 =
                if s.EnableP2 then
                    (if s.P2Run then 0x08uy else 0uy) ||| (if s.P2Jump then 0x10uy else 0uy)
                else
                    0uy

            p1 ||| p2
