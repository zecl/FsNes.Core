namespace FsNes.Core.Mapper

open FsNes.Core.Cartridge

module MapperNsf =

    [<NoComparison; ReferenceEquality>]
    type Chips =
        { Vrc6: Vrc6Audio option
          Vrc7: Vrc7Audio option
          Sunsoft5B: Fme75BAudio option
          Namco163: Namco163Audio option }

    [<NoComparison>]
    type State = { Banks: byte[]; Chips: Chips }

    [<Literal>]
    let private Page = 0x1000

    let noChips =
        { Vrc6 = None
          Vrc7 = None
          Sunsoft5B = None
          Namco163 = None }

    let chipsFor (expansionFlags: byte) : Chips =
        let has bit = expansionFlags &&& bit <> 0uy

        { Vrc6 = (if has 0x01uy then Some(Vrc6Audio()) else None)
          Vrc7 = (if has 0x02uy then Some(Vrc7Audio()) else None)
          Namco163 = (if has 0x10uy then Some(Namco163Audio()) else None)
          Sunsoft5B = (if has 0x20uy then Some(Fme75BAudio()) else None) }

    let flagsOf (c: Chips) : byte =
        (if c.Vrc6.IsSome then 0x01uy else 0uy)
        ||| (if c.Vrc7.IsSome then 0x02uy else 0uy)
        ||| (if c.Namco163.IsSome then 0x10uy else 0uy)
        ||| (if c.Sunsoft5B.IsSome then 0x20uy else 0uy)

    let isBankRegister (addr: uint16) : bool = addr >= 0x5FF8us && addr <= 0x5FFFus

    let write (state: State) (addr: uint16) (value: byte) : State =
        if isBankRegister addr then
            let banks = Array.copy state.Banks
            banks.[int addr - 0x5FF8] <- value
            { state with Banks = banks }
        else
            state

    let writeAudio (state: State) (addr: uint16) (value: byte) : unit =
        let c = state.Chips
        let a = int addr

        match c.Vrc6 with
        | Some audio when
            (a >= 0x9000 && a <= 0x9003)
            || (a >= 0xA000 && a <= 0xA002)
            || (a >= 0xB000 && a <= 0xB002)
            ->
            audio.Write((a >>> 12) - 9, a &&& 3, value)
        | _ -> ()

        match c.Vrc7 with
        | Some audio when a = 0x9010 -> audio.SetAddr value
        | Some audio when a = 0x9030 -> audio.WriteData value
        | _ -> ()

        match c.Sunsoft5B with
        | Some audio when a >= 0xC000 -> audio.Write(addr, value)
        | _ -> ()

        match c.Namco163 with
        | Some audio when a >= 0x4800 && a < 0x5000 -> audio.WriteData value
        | Some audio when a >= 0xF800 -> audio.SetAddr value
        | _ -> ()

    let readAudio (state: State) (addr: uint16) : byte voption =
        match state.Chips.Namco163 with
        | Some audio when addr >= 0x4800us && addr < 0x5000us -> ValueSome(audio.ReadData())
        | _ -> ValueNone

    let level (state: State) : int =
        let c = state.Chips

        (match c.Vrc6 with
         | Some a -> a.Level * ExpansionVolume.Vrc6
         | None -> 0)
        + (match c.Vrc7 with
           | Some a -> a.Level * ExpansionVolume.Vrc7
           | None -> 0)
        + (match c.Sunsoft5B with
           | Some a -> a.Level * ExpansionVolume.Sunsoft5B
           | None -> 0)
        + (match c.Namco163 with
           | Some a -> a.Level * ExpansionVolume.namco163 None
           | None -> 0)

    let tickAudio (state: State) : unit =
        let c = state.Chips
        c.Vrc6 |> Option.iter (fun a -> a.TickCpuCycle())
        c.Vrc7 |> Option.iter (fun a -> a.TickCpuCycle())
        c.Sunsoft5B |> Option.iter (fun a -> a.TickCpuCycle())
        c.Namco163 |> Option.iter (fun a -> a.TickCpuCycle())

    let private offset (state: State) (cart: Cartridge) (window: int) : int =
        let pages = max 1 (cart.PrgRom.Length / Page)
        (int state.Banks.[window] % pages) * Page

    let cpuRead (state: State) (cart: Cartridge) (addr: uint16) : byte =
        let a = int addr - 0x8000
        cart.PrgRom.[offset state cart (a / Page) + (a &&& (Page - 1))]

    let prgBankOffsets (state: State) (cart: Cartridge) : int[] =
        Array.init 4 (fun r -> offset state cart (r * 2))
