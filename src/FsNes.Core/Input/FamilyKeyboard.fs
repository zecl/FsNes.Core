namespace FsNes.Core.Input

type FamilyKeyboardState =
    { Attached: bool
      Row: int
      Column: int
      Enabled: bool
      Pressed: bool[] }

module FamilyKeyboard =

    let keys: string[] =
        [| "F8 Return LeftBracket RightBracket Kana RightShift Yen Stop"
           "F7 AtSign Colon SemiColon Underscore Slash Minus Caret"
           "F6 O L K Dot Comma P Num0"
           "F5 I U J M N Num9 Num8"
           "F4 Y G H B V Num7 Num6"
           "F3 T R D F C Num5 Num4"
           "F2 W S A X Z E Num3"
           "F1 Esc Q Ctrl LeftShift Grph Num1 Num2"
           "ClrHome Up Right Left Down Space Del Ins" |]
        |> Array.collect (fun row -> row.Split ' ')

    let indexOf (name: string) : int option =
        keys |> Array.tryFindIndex (fun k -> k = name)

    let initial: FamilyKeyboardState =
        { Attached = false
          Row = 0
          Column = 0
          Enabled = false
          Pressed = Array.zeroCreate keys.Length }

    let attached: FamilyKeyboardState = { initial with Attached = true }

    let setKeys (pressed: int seq) (s: FamilyKeyboardState) : FamilyKeyboardState =
        let p = Array.zeroCreate keys.Length

        for i in pressed do
            if i >= 0 && i < p.Length then
                p.[i] <- true

        { s with Pressed = p }

    let writeControl (value: byte) (s: FamilyKeyboardState) : FamilyKeyboardState =
        if not s.Attached then
            s
        else
            let column = int ((value &&& 0x02uy) >>> 1)

            let row =
                if s.Column = 1 && column = 0 then
                    (s.Row + 1) % 10
                else
                    s.Row

            let row = if value &&& 0x01uy <> 0uy then 0 else row

            { s with
                Row = row
                Column = column
                Enabled = value &&& 0x04uy <> 0uy }

    let activeKeys (s: FamilyKeyboardState) : byte =
        if s.Row >= 9 then
            0uy
        else
            let b = s.Row * 8 + (if s.Column = 1 then 4 else 0)
            let mutable v = 0uy

            for i in 0..3 do
                if s.Pressed.[b + i] then
                    v <- v ||| (1uy <<< i)

            v

    let read4017 (s: FamilyKeyboardState) : byte =
        if s.Attached && s.Enabled then
            ((~~~(activeKeys s)) <<< 1) &&& 0x1Euy
        else
            0uy
