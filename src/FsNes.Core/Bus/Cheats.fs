namespace FsNes.Core.Bus

[<Struct>]
type CheatCode =
    { Address: uint16
      Value: byte
      Compare: byte voption }

module Cheat =

    let private letters = "APZLGITYEOXUKSVN"

    let decodeGameGenie (text: string) : Result<CheatCode, string> =
        let s = text.Trim().ToUpperInvariant()

        if s.Length <> 6 && s.Length <> 8 then
            Error(sprintf "ゲームジーニーのコードは 6 文字か 8 文字: %s" text)
        else
            match s |> Seq.tryFind (fun c -> letters.IndexOf c < 0) with
            | Some c -> Error(sprintf "ゲームジーニーで使わない文字: %c" c)
            | None ->
                let n = s |> Seq.map (fun c -> letters.IndexOf c) |> Array.ofSeq

                let address =
                    0x8000
                    ||| ((n.[3] &&& 7) <<< 12)
                    ||| ((n.[5] &&& 7) <<< 8)
                    ||| ((n.[4] &&& 8) <<< 8)
                    ||| ((n.[2] &&& 7) <<< 4)
                    ||| ((n.[1] &&& 8) <<< 4)
                    ||| (n.[4] &&& 7)
                    ||| (n.[3] &&& 8)

                let last = if s.Length = 6 then n.[5] else n.[7]

                let value =
                    ((n.[1] &&& 7) <<< 4)
                    ||| ((n.[0] &&& 8) <<< 4)
                    ||| (n.[0] &&& 7)
                    ||| (last &&& 8)

                let compare =
                    if s.Length = 8 then
                        ValueSome(
                            byte (
                                ((n.[7] &&& 7) <<< 4)
                                ||| ((n.[6] &&& 8) <<< 4)
                                ||| (n.[6] &&& 7)
                                ||| (n.[5] &&& 8)
                            )
                        )
                    else
                        ValueNone

                Ok
                    { Address = uint16 address
                      Value = byte value
                      Compare = compare }

    let private hex (s: string) (digits: int) =
        let s = s.Trim().TrimStart('$').ToUpperInvariant()

        if s.Length = 0 || s.Length > digits then
            None
        else
            s
            |> Seq.fold
                (fun acc c ->
                    match acc, "0123456789ABCDEF".IndexOf c with
                    | Some v, d when d >= 0 -> Some(v * 16 + d)
                    | _ -> None)
                (Some 0)

    let decodeRaw (text: string) : Result<CheatCode, string> =
        match text.Split(':') with
        | [| a; v |] ->
            match hex a 4, hex v 2 with
            | Some a, Some v ->
                Ok
                    { Address = uint16 a
                      Value = byte v
                      Compare = ValueNone }
            | _ -> Error(sprintf "番地は 16 進 4 桁まで、値は 2 桁まで: %s" text)
        | _ -> Error(sprintf "番地:値 の形で書く: %s" text)

    let parse (text: string) : Result<CheatCode, string> =
        if text.Contains ":" then
            decodeRaw text
        else
            decodeGameGenie text

    let formatLine (text: string) (enabled: bool) : string =
        (if enabled then "+" else "-") + text.Trim()

    let parseLines (lines: string seq) : (string * bool) list =
        [ for l in lines do
              let l = l.Trim()

              if l.Length > 1 && (l.[0] = '+' || l.[0] = '-') then
                  let text = l.Substring(1).Trim()

                  if Result.isOk (parse text) then
                      yield text, l.[0] = '+' ]

type CheatTable() =
    let mutable table: int[] = [||]

    let key (address: uint16) =
        if address < 0x2000us then
            int (address &&& 0x7FFus)
        else
            int address

    member val Active = false with get, set

    member this.Set(codes: CheatCode[]) =
        if codes.Length = 0 then
            this.Active <- false
        else
            if table.Length = 0 then
                table <- Array.create 0x10000 -1
            else
                Array.fill table 0 table.Length -1

            for c in codes do
                let cmp =
                    match c.Compare with
                    | ValueSome v -> 0x10000 ||| (int v <<< 8)
                    | ValueNone -> 0

                table.[key c.Address] <- cmp ||| int c.Value

            this.Active <- true

    member _.Apply(address: uint16, value: byte) : byte =
        let e = table.[key address]

        if e < 0 then
            value
        elif e &&& 0x10000 <> 0 && byte ((e >>> 8) &&& 0xFF) <> value then
            value
        else
            byte (e &&& 0xFF)
