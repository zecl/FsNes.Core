namespace FsNes.Core.Mapper

open FsNes.Core.Ppu
open FsNes.Core.Cartridge

[<NoComparison>]
type MapperState =
    | Nrom
    | Uxrom of Mapper2.State
    | Un1rom of Mapper2.State
    | Axrom of Mapper7.State
    | Cnrom of Mapper3.State
    | Gxrom of Mapper66.State
    | IremLrog017 of Mapper77.State
    | Namco210 of Mapper210.State
    | Colordreams of Mapper11.State
    | Camerica of Mapper71.State
    | Mmc1 of Mapper1.State
    | Mmc1a of Mapper1.State
    | Mmc3 of Mapper4.State
    | TxSRom of Mapper4.State
    | Mmc2 of Mapper9.State * Mmc2LatchUnit
    | Mmc4 of Mapper10.State * Mmc2LatchUnit
    | Vrc of Vrc.State * Vrc.Variant * VrcIrq
    | Vrc1 of Vrc1.State
    | Vrc3 of Vrc3.State * Vrc3Irq
    | Vrc6 of Vrc6.State * Vrc.Variant * VrcIrq * Vrc6Audio
    | Bandai of BandaiFcg.State * BandaiFcgIrq * SerialEeprom
    | Namcot76 of Mapper76.State
    | Namcot108 of Mapper206.State
    | Namcot3425 of Mapper206.State
    | Namco118 of Mapper206.State
    | Namcot3453 of Mapper206.State * bool
    | Namco163 of Namco163.State * Namco163Irq * Namco163Audio
    | Mmc5 of Mapper5.State * Mmc5Runtime * Mmc5Irq
    | Vrc7 of Vrc7.State * Vrc.Variant * VrcIrq * Vrc7Audio
    | Jaleco of Mapper18.State * JalecoSs88006Irq
    | Sunsoft of Fme7.State * Fme7Irq * Fme75BAudio
    | Irem of Mapper65.State * IremH3001Irq
    | TaitoX1005 of Mapper80.State
    | Sunsoft4 of Mapper68.State
    | Sunsoft3 of Mapper67.State * Sunsoft3Irq
    | TaitoTc0190 of Mapper33.State
    | TaitoTc0690 of Mapper33.State
    | JalecoJf13 of Mapper86.State
    | IremG101 of Mapper32.State
    | JalecoJfxx of Mapper87.State
    | JalecoJf11 of Mapper66.State
    | Sunsoft1 of Mapper184.State
    | IremTamS1 of Mapper97.State
    | CnromProtect of Mapper185.State
    | Bandai74161 of Mapper70.State
    | TaitoX1017 of Mapper82.State
    | Uxrom180 of Mapper180.State
    | JalecoJf17 of Mapper72.State
    | JalecoJf19 of Mapper72.State
    | JalecoJf16 of Mapper78.State
    | Sunsoft2 of Mapper93.State
    | Sunsoft89 of Mapper89.State
    | OekaKids of Mapper96Unit
    | Nina001 of Mapper34.State
    | Bnrom of Mapper34.State
    | Cprom of Mapper13.State
    | Bf9096 of Mapper232.State
    | InlNsf of Mapper31.State
    | Action52 of Mapper228.State
    | Action53 of Mapper28.State
    | Nsf of MapperNsf.State

type PrgWrite =
    | Other = 0
    | Same = 1
    | Keeps = 2
    | Moves = 3

module Mapper =

    let create (cart: Cartridge) : MapperState option =
        match cart.Header.Mapper with
        | 0 -> Some Nrom
        | 2 -> Some(Uxrom Mapper2.initial)
        | 94 -> Some(Un1rom Mapper2.initial)
        | 7 -> Some(Axrom Mapper7.initial)
        | 1 -> Some(Mmc1 Mapper1.initial)
        | 155 -> Some(Mmc1a Mapper1.initial)
        | 3 -> Some(Cnrom Mapper3.initial)
        | 13 -> Some(Cprom Mapper13.initial)
        | 4 -> Some(Mmc3 Mapper4.initial)
        | 118 -> Some(TxSRom Mapper4.initial)
        | 11 -> Some(Colordreams Mapper11.initial)
        | 66 -> Some(Gxrom Mapper66.initial)
        | 77 -> Some(IremLrog017 Mapper77.initial)
        | 210 ->
            let variant =
                if cart.Header.Submapper = Some 2 then
                    Mapper210.Namco340
                else
                    Mapper210.Namco175

            Some(Namco210(Mapper210.initial variant cart.Header.Mirror))
        | 71 -> Some(Camerica Mapper71.initial)
        | 232 -> Some(Bf9096 Mapper232.initial)
        | 31 -> Some(InlNsf(Mapper31.initial ()))
        | 9 -> Some(Mmc2(Mapper9.initial, Mmc2LatchUnit()))
        | 10 -> Some(Mmc4(Mapper10.initial, Mmc2LatchUnit()))
        | 75 -> Some(Vrc1 Vrc1.initial)
        | 73 -> Some(Vrc3(Vrc3.initial, Vrc3Irq()))
        | 21
        | 22
        | 23
        | 25 ->
            let variant = Vrc.variantForBoard cart.Header.Mapper cart.Header.Submapper
            Some(Vrc(Vrc.initialFor variant, variant, VrcIrq()))
        | 24
        | 26 -> Some(Vrc6(Vrc6.initial, Vrc6.variantFor6 cart.Header.Mapper, VrcIrq(), Vrc6Audio()))
        | 16 ->
            if cart.Header.Submapper = Some 4 then
                Some(Bandai(BandaiFcg.initialFcg12, BandaiFcgIrq(true), SerialEeprom(C24C02)))
            else
                Some(Bandai(BandaiFcg.initial, BandaiFcgIrq(), SerialEeprom(C24C02)))
        | 76 -> Some(Namcot76 Mapper76.initial)
        | 206 -> Some(Namcot108 Mapper206.initial)
        | 95 -> Some(Namcot3425 Mapper206.initial)
        | 88 -> Some(Namco118 Mapper206.initial)
        | 154 -> Some(Namcot3453(Mapper206.initial, false))
        | 19 -> Some(Namco163(Namco163.initial, Namco163Irq(), Namco163Audio()))
        | 5 -> Some(Mmc5(Mapper5.initial, Mmc5Runtime(), Mmc5Irq()))
        | 85 -> Some(Vrc7(Vrc7.initial, Vrc7.variantFor7 cart.Header.Mapper, VrcIrq(), Vrc7Audio()))
        | 18 -> Some(Jaleco(Mapper18.initial, JalecoSs88006Irq()))
        | 69 -> Some(Sunsoft(Fme7.initial, Fme7Irq(), Fme75BAudio()))
        | 65 -> Some(Irem(Mapper65.initial, IremH3001Irq()))
        | 80
        | 207 -> Some(TaitoX1005(Mapper80.initial cart.Header.Mirror))
        | 68 -> Some(Sunsoft4 Mapper68.initial)
        | 67 -> Some(Sunsoft3(Mapper67.initial, Sunsoft3Irq()))
        | 33 -> Some(TaitoTc0190(Mapper33.initial cart.Header.Mirror))
        | 48 -> Some(TaitoTc0690(Mapper33.initial cart.Header.Mirror))
        | 86 -> Some(JalecoJf13 Mapper86.initial)
        | 32 -> Some(IremG101(Mapper32.initial cart.Header.Mirror))
        | 87 -> Some(JalecoJfxx Mapper87.initial)
        | 140 -> Some(JalecoJf11 Mapper66.initial)
        | 184 -> Some(Sunsoft1 Mapper184.initial)
        | 97 -> Some(IremTamS1(Mapper97.initial cart.Header.Mirror))
        | 185 -> Some(CnromProtect(Mapper185.create cart))
        | 70 -> Some(Bandai74161(Mapper70.initial Mapper70.Hardwired))
        | 152 -> Some(Bandai74161(Mapper70.initial Mapper70.MirrorControl))
        | 82 -> Some(TaitoX1017(Mapper82.initial cart.Header.Mirror))
        | 180 -> Some(Uxrom180 Mapper180.initial)
        | 72 -> Some(JalecoJf17 Mapper72.initial)
        | 92 -> Some(JalecoJf19 Mapper72.initial)
        | 78 when Mapper78.isSingleScreen cart.Header -> Some(JalecoJf16(Mapper78.initial SingleScreenLower))
        | 78 -> Some(JalecoJf16(Mapper78.initial cart.Header.Mirror))
        | 93 -> Some(Sunsoft2 Mapper93.initial)
        | 89 -> Some(Sunsoft89 Mapper89.initial)
        | 96 -> Some(OekaKids(Mapper96Unit()))
        | 34 when Mapper34.isBnrom cart.Header -> Some(Bnrom Mapper34.initial)
        | 34 -> Some(Nina001 Mapper34.initial)
        | 228 -> Some(Action52 Mapper228.initial)
        | 28 -> Some(Action53 Mapper28.initial)
        | 153 -> Some(Bandai(BandaiFcg.initial153, BandaiFcgIrq(), SerialEeprom(C24C02)))
        | 159 -> Some(Bandai(BandaiFcg.initial159, BandaiFcgIrq(), SerialEeprom(X24C01)))
        | _ -> None

    let needsChrRom (mapper: int) : bool =
        match mapper with
        | 72
        | 78
        | 92 -> true
        | _ -> false

    let cpuRead (state: MapperState) (cart: Cartridge) (addr: uint16) : byte =
        match state with
        | Nrom -> Mapper0.cpuRead cart addr
        | Nsf s -> MapperNsf.cpuRead s cart addr
        | Uxrom s -> Mapper2.cpuRead s cart addr
        | Un1rom s -> Mapper2.cpuRead s cart addr
        | Axrom s -> Mapper7.cpuRead s cart addr
        | Cnrom _ -> Mapper3.cpuRead cart addr
        | Cprom _ -> Mapper0.cpuRead cart addr
        | Gxrom s -> Mapper66.cpuRead s cart addr
        | IremLrog017 s -> Mapper77.cpuRead s cart addr
        | Namco210 s -> Mapper210.cpuRead s cart addr
        | Colordreams s -> Mapper11.cpuRead s cart addr
        | Camerica s -> Mapper71.cpuRead s cart addr
        | Bf9096 s -> Mapper232.cpuRead s cart addr
        | InlNsf s -> Mapper31.cpuRead s cart addr
        | Mmc1 s -> Mapper1.cpuRead s cart addr
        | Mmc1a s -> Mapper1.cpuReadA s cart addr
        | Mmc3 s -> Mapper4.cpuRead s cart addr
        | TxSRom s -> Mapper4.cpuRead s cart addr
        | Mmc2(s, _) -> Mapper9.cpuRead s cart addr
        | Mmc4(s, _) -> Mapper10.cpuRead s cart addr
        | Vrc(s, v, _) -> Vrc.cpuRead v s cart addr
        | Vrc1 s -> Vrc1.cpuRead s cart addr
        | Vrc3(s, _) -> Vrc3.cpuRead s cart addr
        | Vrc6(s, v, _, _) -> Vrc6.cpuRead v s cart addr
        | Bandai(s, _, _) -> BandaiFcg.cpuRead s cart addr
        | Namcot76 s -> Mapper76.cpuRead s cart addr
        | Namcot108 s -> Mapper206.cpuRead s cart addr
        | Namcot3425 s -> Mapper206.cpuRead s cart addr
        | Namco118 s -> Mapper206.cpuRead s cart addr
        | Namcot3453(s, _) -> Mapper206.cpuRead s cart addr
        | Namco163(s, _, _) -> Namco163.cpuRead s cart addr
        | Mmc5(s, _, _) -> Mapper5.cpuRead s cart addr
        | Vrc7(s, _, _, _) -> Vrc7.cpuRead s cart addr
        | Jaleco(s, _) -> Mapper18.cpuRead s cart addr
        | Sunsoft(s, _, _) -> Fme7.cpuRead s cart addr
        | Irem(s, _) -> Mapper65.cpuRead s cart addr
        | TaitoX1005 s -> Mapper80.cpuRead s cart addr
        | Sunsoft4 s -> Mapper68.cpuRead s cart addr
        | Sunsoft3(s, _) -> Mapper67.cpuRead s cart addr
        | TaitoTc0190 s
        | TaitoTc0690 s -> Mapper33.cpuRead s cart addr
        | JalecoJf13 s -> Mapper86.cpuRead s cart addr
        | JalecoJfxx _ -> Mapper87.cpuRead cart addr
        | JalecoJf11 s -> Mapper66.cpuRead s cart addr
        | Sunsoft1 _ -> Mapper184.cpuRead cart addr
        | IremTamS1 s -> Mapper97.cpuRead s cart addr
        | CnromProtect _ -> Mapper185.cpuRead cart addr
        | Bandai74161 s -> Mapper70.cpuRead s cart addr
        | TaitoX1017 s -> Mapper82.cpuRead s cart addr
        | Uxrom180 s -> Mapper180.cpuRead s cart addr
        | JalecoJf17 s -> Mapper72.cpuRead s cart addr
        | JalecoJf19 s -> Mapper72.cpuReadJf19 s cart addr
        | JalecoJf16 s -> Mapper78.cpuRead s cart addr
        | Sunsoft2 s -> Mapper93.cpuRead s cart addr
        | Sunsoft89 s -> Mapper89.cpuRead s cart addr
        | OekaKids u -> Mapper96.cpuRead u.State cart addr
        | Nina001 s
        | Bnrom s -> Mapper34.cpuRead s cart addr
        | Action52 s -> Mapper228.cpuRead s cart addr
        | Action53 s -> Mapper28.cpuRead s cart addr
        | IremG101 s -> Mapper32.cpuRead s cart addr


    let cpuReadBus (state: MapperState) (cart: Cartridge) (addr: uint16) (openBus: byte) : byte =
        match state with
        | Mmc5(s, _, _) -> Mapper5.cpuReadBus s cart addr openBus
        | _ -> cpuRead state cart addr

    let markRmwDummyWrite (state: MapperState) : MapperState voption =
        match state with
        | Mmc1 s -> ValueSome(Mmc1 { s with IgnoreNextWrite = true })
        | Mmc1a s -> ValueSome(Mmc1a { s with IgnoreNextWrite = true })
        | _ -> ValueNone

    let private conflicted (state: MapperState) (cart: Cartridge) (addr: uint16) (value: byte) : byte =
        match cart.Header.Submapper with
        | Some 2 -> value &&& cpuRead state cart addr
        | _ -> value

    let cpuWrite (state: MapperState) (cart: Cartridge) (addr: uint16) (value: byte) : MapperState =
        match state with
        | Nrom -> state
        | Nsf s -> Nsf(MapperNsf.write s addr value)
        | Uxrom s -> Uxrom(Mapper2.write s (conflicted state cart addr value))
        | Un1rom s -> Un1rom(Mapper2.write s ((value >>> 2) &&& 0x07uy))
        | Axrom s -> Axrom(Mapper7.write s (conflicted state cart addr value))
        | Cnrom s -> Cnrom(Mapper3.write s (conflicted state cart addr value))
        | Cprom s -> Cprom(Mapper13.write s value)
        | Gxrom s -> Gxrom(Mapper66.write s value)
        | IremLrog017 s -> IremLrog017(Mapper77.write s value)
        | Namco210 s -> Namco210(Mapper210.write s addr value)
        | Colordreams s -> Colordreams(Mapper11.write s (conflicted state cart addr value))
        | Camerica s -> Camerica(Mapper71.write s addr value)
        | Bf9096 s -> Bf9096(Mapper232.write s addr value)
        | InlNsf s -> InlNsf(Mapper31.write s addr value)
        | Mmc1 s -> Mmc1(Mapper1.write s addr value)
        | Mmc1a s -> Mmc1a(Mapper1.write s addr value)
        | Mmc3 s -> Mmc3(Mapper4.write s addr value)
        | TxSRom s -> TxSRom(Mapper4.write s addr value)
        | Mmc2(s, latch) -> Mmc2(Mapper9.write s addr value, latch)
        | Mmc4(s, latch) -> Mmc4(Mapper10.write s addr value, latch)
        | Vrc(s, v, irq) -> Vrc(Vrc.write v s addr value, v, irq)
        | Vrc1 s -> Vrc1(Vrc1.write s addr value)
        | Vrc3(s, irq) -> Vrc3(Vrc3.write s addr value, irq)
        | Vrc6(s, v, irq, audio) -> Vrc6(Vrc6.write v s addr value, v, irq, audio)
        | Bandai(s, irq, eeprom) -> Bandai(BandaiFcg.write s addr value, irq, eeprom)
        | Namcot76 s -> Namcot76(Mapper76.write s addr value)
        | Namcot108 s -> Namcot108(Mapper206.write s addr value)
        | Namcot3425 s -> Namcot3425(Mapper206.write s addr value)
        | Namco118 s -> Namco118(Mapper206.write s addr value)
        | Namcot3453(s, _) -> Namcot3453(Mapper206.write s addr value, value &&& 0x40uy <> 0uy)
        | Namco163(s, irq, audio) -> Namco163(Namco163.write s addr value, irq, audio)
        | Mmc5 _ -> state
        | Vrc7(s, v, irq, audio) -> Vrc7(Vrc7.write v s addr value, v, irq, audio)
        | Jaleco(s, irq) -> Jaleco(Mapper18.write s addr value, irq)
        | Sunsoft(s, irq, audio) -> Sunsoft(Fme7.write s addr value, irq, audio)
        | Irem(s, irq) -> Irem(Mapper65.write s addr value, irq)
        | TaitoX1005 _ -> state
        | Sunsoft4 s -> Sunsoft4(Mapper68.write s addr value)
        | Sunsoft3(s, irq) -> Sunsoft3(Mapper67.write s addr value, irq)
        | TaitoTc0190 s -> TaitoTc0190(Mapper33.write s addr value)
        | TaitoTc0690 s -> TaitoTc0690(Mapper48.write s addr value)
        | JalecoJf13 _ -> state
        | JalecoJfxx _ -> state
        | JalecoJf11 _ -> state
        | Sunsoft1 _ -> state
        | IremTamS1 s -> IremTamS1(Mapper97.write s value)
        | CnromProtect s -> CnromProtect(Mapper185.write s cart value)
        | Bandai74161 s -> Bandai74161(Mapper70.write s value)
        | TaitoX1017 _ -> state
        | Uxrom180 s -> Uxrom180(Mapper180.write s value)
        | JalecoJf17 s -> JalecoJf17(Mapper72.write s value)
        | JalecoJf19 s -> JalecoJf19(Mapper72.writeJf19 s value)
        | JalecoJf16 s when Mapper78.isSingleScreen cart.Header -> JalecoJf16(Mapper78.writeSingleScreen s value)
        | JalecoJf16 s -> JalecoJf16(Mapper78.write s value)
        | Sunsoft2 s -> Sunsoft2(Mapper93.write s value)
        | Sunsoft89 s -> Sunsoft89(Mapper89.write s value)
        | OekaKids u ->
            u.Write value
            state
        | Nina001 _ -> state
        | Bnrom s -> Bnrom(Mapper34.writeBnrom s cart addr value)
        | Action52 s -> Action52(Mapper228.write s addr value)
        | Action53 s when addr < 0x6000us -> Action53(Mapper28.select s value)
        | Action53 s -> Action53(Mapper28.write s value)
        | IremG101 s -> IremG101(Mapper32.write s addr value)

    let applyIrqWrite (state: MapperState) (irq: Mmc3Irq) (addr: uint16) (value: byte) : unit =
        match state with
        | Mmc3 _
        | TxSRom _ when addr >= 0xC000us ->
            match addr < 0xE000us, int addr &&& 1 with
            | true, 0 -> irq.SetLatch value
            | true, _ -> irq.ScheduleReload()
            | false, 0 -> irq.Disable()
            | false, _ -> irq.Enable()
        | TaitoTc0690 _ ->
            match int addr &&& 0xE003 with
            | 0xC000 ->
                irq.Acknowledge()
                irq.SetLatch(value ^^^ 0xFFuy)
            | 0xC001 ->
                irq.Acknowledge()
                irq.ScheduleReload()
            | 0xC002 -> irq.Enable()
            | 0xC003 -> irq.Disable()
            | _ -> ()
        | _ -> ()

    let noPrgRamRead (state: MapperState) (addr: uint16) (openBus: byte) : byte =
        match state with
        | Vrc(s, v, _) -> Vrc.latchRead v s addr openBus
        | _ -> openBus

    let noPrgRamWrite (state: MapperState) (addr: uint16) (value: byte) : MapperState =
        match state with
        | Vrc(s, v, irq) when v.Wram = Vrc.OneBitLatch -> Vrc(Vrc.latchWrite v s addr value, v, irq)
        | _ -> state

    let applyVrcIrqWrite (state: MapperState) (addr: uint16) (value: byte) : unit =
        match state with
        | Vrc(_, v, irq) when (not v.IsVrc2) && Vrc.regGroup addr = 0xF000 ->
            match Vrc.regIndex v addr with
            | 0 -> irq.SetLatchLo value
            | 1 -> irq.SetLatchHi value
            | 2 -> irq.SetControl value
            | _ -> irq.Ack()
        | Vrc6(_, v, irq, _) when Vrc.regGroup addr = 0xF000 ->
            match Vrc.regIndex v addr with
            | 0 -> irq.SetLatch value
            | 1 -> irq.SetControl value
            | _ -> irq.Ack()
        | _ -> ()

    let applyVrc7IrqWrite (state: MapperState) (addr: uint16) (value: byte) : unit =
        match state with
        | Vrc7(_, v, irq, _) ->
            match Vrc.regGroup addr, Vrc.regIndex v addr with
            | 0xE000, 1 -> irq.SetLatch value
            | 0xF000, 0 -> irq.SetControl value
            | 0xF000, 1 -> irq.Ack()
            | _ -> ()
        | _ -> ()

    let applyVrc7AudioWrite (state: MapperState) (addr: uint16) (value: byte) : unit =
        match state with
        | Vrc7(_, v, _, audio) ->
            if Vrc.regGroup addr = 0x9000 && Vrc.regIndex v addr = 1 then
                if int addr &&& 0x20 = 0 then
                    audio.SetAddr value
                else
                    audio.WriteData value
            elif Vrc.regGroup addr = 0xE000 && Vrc.regIndex v addr = 0 then
                audio.SetSilence(value &&& 0x40uy <> 0uy)
        | _ -> ()

    let applyVrc6AudioWrite (state: MapperState) (addr: uint16) (value: byte) : unit =
        match state with
        | Vrc6(_, v, _, audio) ->
            match Vrc.regGroup addr with
            | 0x9000 -> audio.Write(0, Vrc.regIndex v addr, value)
            | 0xA000 -> audio.Write(1, Vrc.regIndex v addr, value)
            | 0xB000 -> audio.Write(2, Vrc.regIndex v addr, value)
            | _ -> ()
        | _ -> ()

    let applyVrc3IrqWrite (state: MapperState) (addr: uint16) (value: byte) : unit =
        match state with
        | Vrc3(_, irq) ->
            match int addr &&& 0xF000 with
            | 0x8000 -> irq.SetLatchNibble(0, value)
            | 0x9000 -> irq.SetLatchNibble(1, value)
            | 0xA000 -> irq.SetLatchNibble(2, value)
            | 0xB000 -> irq.SetLatchNibble(3, value)
            | 0xC000 -> irq.SetControl value
            | 0xD000 -> irq.Ack()
            | _ -> ()
        | _ -> ()

    let applyBandaiIrqWrite (state: MapperState) (addr: uint16) (value: byte) : unit =
        match state with
        | Bandai(s, irq, _) ->
            let inBand =
                match s.Variant with
                | BandaiFcg.Lz93d50
                | BandaiFcg.Lz93d50Sram
                | BandaiFcg.Lz93d50C01 -> addr >= 0x8000us
                | BandaiFcg.Fcg12 -> addr >= 0x6000us && addr < 0x8000us

            if inBand then
                match int addr &&& 0x000F with
                | 0x0A -> irq.SetControl value
                | 0x0B -> irq.SetLatchLo value
                | 0x0C -> irq.SetLatchHi value
                | _ -> ()
        | _ -> ()

    let applyBandaiEepromWrite (state: MapperState) (addr: uint16) (value: byte) : unit =
        match state with
        | Bandai(s, _, eeprom) when BandaiFcg.hasEeprom s.Variant && int addr &&& 0x000F = 0x0D ->
            let scl = (int value &&& 0x20) >>> 5
            let sda = (int value &&& 0x40) >>> 6
            eeprom.Write(scl, sda)
        | _ -> ()

    let applyJalecoIrqWrite (state: MapperState) (addr: uint16) (value: byte) : unit =
        match state with
        | Jaleco(_, irq) ->
            match int addr &&& 0xF003 with
            | 0xE000 -> irq.SetReloadNibble(0, value)
            | 0xE001 -> irq.SetReloadNibble(1, value)
            | 0xE002 -> irq.SetReloadNibble(2, value)
            | 0xE003 -> irq.SetReloadNibble(3, value)
            | 0xF000 -> irq.Reload()
            | 0xF001 -> irq.SetControl value
            | _ -> ()
        | _ -> ()

    let applyIremIrqWrite (state: MapperState) (addr: uint16) (value: byte) : unit =
        match state with
        | Irem(_, irq) ->
            match int addr &&& 0xF007 with
            | 0x9003 -> irq.SetEnable value
            | 0x9004 -> irq.ReloadCounter()
            | 0x9005 -> irq.SetReloadHi value
            | 0x9006 -> irq.SetReloadLo value
            | _ -> ()
        | _ -> ()

    let applySunsoft3IrqWrite (state: MapperState) (addr: uint16) (value: byte) : unit =
        match state with
        | Sunsoft3(_, irq) ->
            match int addr &&& 0xF800 with
            | 0xC800 -> irq.WriteCounter value
            | 0xD800 -> irq.SetControl value
            | a when a &&& 0x0800 = 0 -> irq.Acknowledge()
            | _ -> ()
        | _ -> ()

    let applyNamco163IrqWrite (state: MapperState) (addr: uint16) (value: byte) : unit =
        match state with
        | Namco163(_, irq, _) ->
            if addr < 0x5800us then
                irq.SetCounterLow value
            else
                irq.SetCounterHigh value
        | _ -> ()

    let namco163IrqRead (state: MapperState) (addr: uint16) : byte voption =
        match state with
        | Namco163(_, irq, _) ->
            if addr < 0x5800us then
                ValueSome(irq.ReadCounterLow())
            else
                ValueSome(irq.ReadCounterHigh())
        | _ -> ValueNone

    let applyNamco163AudioDataWrite (state: MapperState) (value: byte) : unit =
        match state with
        | Namco163(_, _, audio) -> audio.WriteData value
        | Nsf s -> MapperNsf.writeAudio s 0x4800us value
        | _ -> ()

    let expansionAudioRead (state: MapperState) : byte voption =
        match state with
        | Namco163(_, _, audio) -> ValueSome(audio.ReadData())
        | Nsf s -> MapperNsf.readAudio s 0x4800us
        | _ -> ValueNone

    let applyNamco163AudioAddr (state: MapperState) (addr: uint16) (value: byte) : unit =
        match state with
        | Namco163(_, _, audio) when addr >= 0xF800us -> audio.SetAddr value
        | _ -> ()

    let applyNamco163SoundEnable (state: MapperState) (addr: uint16) (value: byte) : unit =
        match state with
        | Namco163(_, _, audio) when addr >= 0xE000us && addr < 0xE800us ->
            audio.SetSoundDisable(value &&& 0x40uy <> 0uy)
        | _ -> ()

    let applyMmc5RegWrite (state: MapperState) (tall: bool) (addr: uint16) (value: byte) : MapperState =
        match state with
        | Mmc5(s, rt, irq) -> Mmc5(Mapper5.write s addr value |> Mapper5.underSpriteSize tall, rt, irq)
        | _ -> state

    let applyMmc5SpriteSize (state: MapperState) (tall: bool) : MapperState =
        match state with
        | Mmc5(s, rt, irq) when s.ChrBgLast && not tall -> Mmc5(Mapper5.underSpriteSize tall s, rt, irq)
        | _ -> state

    let applyMmc5IslandWrite (state: MapperState) (addr: uint16) (value: byte) (rendering: bool) : unit =
        match state with
        | Mmc5(s, rt, irq) ->
            match int addr with
            | a when a <= 0x5015 -> rt.Audio.Write(a, value)
            | 0x5203 -> irq.SetCompare value
            | 0x5204 -> irq.SetEnable value
            | 0x5205 -> rt.SetMultiplicand value
            | 0x5206 -> rt.SetMultiplier value
            | a when a >= 0x5C00 && a <= 0x5FFF && Mapper5.cpuCanWriteExRam s.ExRamMode rendering ->
                rt.WriteExRam(a - 0x5C00, value)
            | _ -> ()
        | _ -> ()

    let mmc5Read (state: MapperState) (addr: uint16) : byte voption =
        match state with
        | Mmc5(s, rt, _) ->
            match int addr with
            | 0x5010 -> ValueSome rt.Audio.PcmStatus
            | 0x5015 -> ValueSome rt.Audio.Status
            | 0x5205 -> ValueSome rt.ProductLow
            | 0x5206 -> ValueSome rt.ProductHigh
            | a when a >= 0x5C00 && a <= 0x5FFF ->
                if s.ExRamMode >= 2 then
                    ValueSome(rt.ReadExRam(a - 0x5C00))
                else
                    ValueSome 0xFFuy
            | _ -> ValueSome 0uy
        | _ -> ValueNone

    let ackMmc5Pcm (state: MapperState) (addr: uint16) : unit =
        match state with
        | Mmc5(_, rt, _) when addr = 0x5010us -> rt.Audio.AckIrq()
        | _ -> ()

    let applyMmc5PrgWrite (state: MapperState) (cart: Cartridge) (addr: uint16) (value: byte) : unit =
        match state with
        | Mmc5(s, _, _) ->
            let w = (int addr - 0x8000) / 0x2000
            let struct (isRom, bank8) = Mapper5.prgWindow s w

            if not isRom && Mapper5.prgRamWritable s && cart.PrgRam.Length > 0 then
                let ram = cart.PrgRam
                let n = max 1 (ram.Length / 0x2000)
                ram.[((bank8 % n) * 0x2000 + (int addr &&& 0x1FFF)) % ram.Length] <- value
        | _ -> ()

    let mmc5PrgRamRead (state: MapperState) (cart: Cartridge) (addr: uint16) : byte voption =
        match state with
        | Mmc5(s, _, _) when cart.PrgRam.Length > 0 ->
            let ram = cart.PrgRam
            let n = max 1 (ram.Length / 0x2000)
            ValueSome ram.[((s.PrgRamBank % n) * 0x2000 + int (addr - 0x6000us)) % ram.Length]
        | _ -> ValueNone

    let mmc5PrgRamWrite (state: MapperState) (cart: Cartridge) (addr: uint16) (value: byte) : bool =
        match state with
        | Mmc5(s, _, _) ->
            if Mapper5.prgRamWritable s && cart.PrgRam.Length > 0 then
                let ram = cart.PrgRam
                let n = max 1 (ram.Length / 0x2000)
                ram.[((s.PrgRamBank % n) * 0x2000 + int (addr - 0x6000us)) % ram.Length] <- value

            true
        | _ -> false

    let expansionRead (state: MapperState) (_addr: uint16) : byte voption =
        match state with
        | Bandai(s, _, eeprom) when BandaiFcg.hasEeprom s.Variant -> ValueSome(byte (eeprom.Read() <<< 4))
        | _ -> ValueNone

    let lowPrgRead (state: MapperState) (cart: Cartridge) (addr: uint16) : byte voption =
        match state with
        | Nrom -> Mapper0.lowRead cart addr
        | _ -> ValueNone

    let isBandaiFcg12 (state: MapperState) : bool =
        match state with
        | Bandai(s, _, _) -> s.Variant = BandaiFcg.Fcg12
        | _ -> false

    let plainPrgRamBand (state: MapperState) : bool =
        match state with
        | Nrom
        | Mmc1 _
        | Mmc1a _
        | Mmc3 _
        | TxSRom _
        | Mmc4 _
        | Mmc5 _
        | Vrc3 _
        | Vrc6 _
        | Vrc7 _
        | Namco163 _
        | Jaleco _
        | Sunsoft _
        | Sunsoft4 _ -> true
        | Vrc(_, v, _) -> v.Wram <> Vrc.OneBitLatch
        | _ -> false

    let vrcIrq (state: MapperState) : VrcIrq option =
        match state with
        | Vrc(_, _, irq)
        | Vrc6(_, _, irq, _)
        | Vrc7(_, _, irq, _) -> Some irq
        | _ -> None

    let tickCycleIrq (state: MapperState) : unit =
        match state with
        | Vrc(_, _, irq)
        | Vrc6(_, _, irq, _)
        | Vrc7(_, _, irq, _) -> irq.TickCpuCycle()
        | Vrc3(_, irq) -> irq.TickCpuCycle()
        | Bandai(_, irq, _) -> irq.TickCpuCycle()
        | Namco163(_, irq, _) -> irq.TickCpuCycle()
        | Jaleco(_, irq) -> irq.TickCpuCycle()
        | Sunsoft(_, irq, _) -> irq.TickCpuCycle()
        | Irem(_, irq) -> irq.TickCpuCycle()
        | Sunsoft3(_, irq) -> irq.TickCpuCycle()
        | _ -> ()

    let cycleIrqQuiet (state: MapperState) : int =
        match state with
        | Vrc(_, _, irq)
        | Vrc6(_, _, irq, _)
        | Vrc7(_, _, irq, _) -> irq.QuietCycles
        | Namco163(_, irq, _) -> irq.QuietCycles
        | Sunsoft(_, irq, _) -> irq.QuietCycles
        | Vrc3(_, irq) -> irq.QuietCycles
        | Bandai(_, irq, _) -> irq.QuietCycles
        | Jaleco(_, irq) -> irq.QuietCycles
        | Irem(_, irq) -> irq.QuietCycles
        | Sunsoft3(_, irq) -> irq.QuietCycles
        | TaitoTc0690 _
        | Mmc5 _ -> System.Int32.MaxValue
        | _ -> 0

    let advanceCycleIrq (state: MapperState) (cycles: int) : unit =
        match state with
        | Vrc(_, _, irq)
        | Vrc6(_, _, irq, _)
        | Vrc7(_, _, irq, _) -> irq.Advance cycles
        | Namco163(_, irq, _) -> irq.Advance cycles
        | Sunsoft(_, irq, _) -> irq.Advance cycles
        | Vrc3(_, irq) -> irq.Advance cycles
        | Bandai(_, irq, _) -> irq.Advance cycles
        | Jaleco(_, irq) -> irq.Advance cycles
        | Irem(_, irq) -> irq.Advance cycles
        | Sunsoft3(_, irq) -> irq.Advance cycles
        | _ -> ()

    let hasCycleWork (state: MapperState) : bool =
        match state with
        | Vrc _
        | Vrc6 _
        | Vrc7 _
        | Vrc3 _
        | Bandai _
        | Namco163 _
        | Jaleco _
        | Sunsoft _
        | Irem _
        | Sunsoft3 _
        | TaitoTc0690 _
        | Mmc5 _
        | Nsf _ -> true
        | _ -> false

    let tickMmc3IrqDelay (state: MapperState) (irq: Mmc3Irq) : unit =
        match state with
        | TaitoTc0690 _ -> irq.TickCpuCycle()
        | _ -> ()

    let cycleIrqPending (state: MapperState) : bool =
        match state with
        | Vrc(_, _, irq)
        | Vrc6(_, _, irq, _)
        | Vrc7(_, _, irq, _) -> irq.Pending
        | Vrc3(_, irq) -> irq.Pending
        | Bandai(_, irq, _) -> irq.Pending
        | Namco163(_, irq, _) -> irq.Pending
        | Jaleco(_, irq) -> irq.Pending
        | Sunsoft(_, irq, _) -> irq.Pending
        | Irem(_, irq) -> irq.Pending
        | Sunsoft3(_, irq) -> irq.Pending
        | _ -> false

    let expansionLevel (state: MapperState) (cart: Cartridge) : int =
        match state with
        | Vrc6(_, _, _, audio) -> audio.Level * ExpansionVolume.Vrc6
        | Vrc7(_, _, _, audio) -> audio.Level * ExpansionVolume.Vrc7
        | Namco163(_, _, audio) -> audio.Level * ExpansionVolume.namco163 cart.Header.Submapper
        | Sunsoft(_, _, audio) -> audio.Level * ExpansionVolume.Sunsoft5B
        | Mmc5(_, rt, _) -> rt.Audio.Level
        | Nsf s -> MapperNsf.level s
        | _ -> 0

    let hasExpansionAudio (state: MapperState) : bool =
        match state with
        | Vrc6 _
        | Vrc7 _
        | Namco163 _
        | Sunsoft _
        | Nsf _ -> true
        | Mmc5(_, rt, _) -> rt.Audio.Running
        | _ -> false

    let observesPpu (state: MapperState) : bool =
        match state with
        | OekaKids _ -> true
        | _ -> false

    let scanlineIrqLine (state: MapperState) : int =
        match state with
        | Mmc5(_, _, irq) -> irq.ArmedLine
        | _ -> -1

    let tickExpansionAudio (state: MapperState) : unit =
        match state with
        | Vrc6(_, _, _, audio) -> audio.TickCpuCycle()
        | Vrc7(_, _, _, audio) -> audio.TickCpuCycle()
        | Namco163(_, _, audio) -> audio.TickCpuCycle()
        | Sunsoft(_, _, audio) -> audio.TickCpuCycle()
        | Mmc5(_, rt, _) -> rt.Audio.TickCpuCycle()
        | Nsf s -> MapperNsf.tickAudio s
        | _ -> ()

    let advanceExpansionAudio (state: MapperState) (cycles: int) : unit =
        match state with
        | Vrc6(_, _, _, audio) -> audio.Advance cycles
        | Vrc7(_, _, _, audio) ->
            for _ in 1..cycles do
                audio.TickCpuCycle()
        | Namco163(_, _, audio) -> audio.Advance cycles
        | Sunsoft(_, _, audio) -> audio.Advance cycles
        | Mmc5(_, rt, _) -> rt.Audio.Advance cycles
        | Nsf s ->
            for _ in 1..cycles do
                MapperNsf.tickAudio s
        | _ -> ()

    let advancesThroughSamples (state: MapperState) : bool =
        match state with
        | Vrc6 _
        | Namco163 _
        | Sunsoft _ -> true
        | _ -> false

    let advanceThroughSamples
        (state: MapperState)
        (cart: Cartridge)
        (cycles: int)
        (marks: int[])
        (from: int)
        (upto: int)
        : unit =
        match state with
        | Vrc6(_, _, _, audio) -> audio.AdvanceThrough(cycles, ExpansionVolume.Vrc6, marks, from, upto)
        | Namco163(_, _, audio) ->
            audio.AdvanceThrough(cycles, ExpansionVolume.namco163 cart.Header.Submapper, marks, from, upto)
        | Sunsoft(_, _, audio) -> audio.AdvanceThrough(cycles, ExpansionVolume.Sunsoft5B, marks, from, upto)
        | _ -> ()

    let mmc5IrqPending (state: MapperState) : bool =
        match state with
        | Mmc5(_, _, irq) -> irq.Pending
        | _ -> false

    let mmc5IrqLine (state: MapperState) : bool =
        match state with
        | Mmc5(_, rt, irq) -> irq.Pending || rt.Audio.IrqPending
        | _ -> false

    let mmc5Irq (state: MapperState) : Mmc5Irq option =
        match state with
        | Mmc5(_, _, irq) -> Some irq
        | _ -> None

    let mapperIrqPending (state: MapperState) (mmc3Irq: Mmc3Irq) : bool =
        match state with
        | Mmc5(_, rt, irq) -> irq.Pending || rt.Audio.IrqPending
        | TaitoTc0690 _ -> mmc3Irq.Pending
        | _ -> cycleIrqPending state

    let applyChrWrite (state: MapperState) (addr: uint16) (value: byte) : unit =
        match state with
        | Mmc2(_, latch)
        | Mmc4(_, latch) -> latch.ApplyChrWrite(addr, value)
        | _ -> ()

    let chrLatch (state: MapperState) : Mmc2LatchUnit option =
        match state with
        | Mmc2(_, latch)
        | Mmc4(_, latch) -> Some latch
        | _ -> None

    let oekaKids (state: MapperState) : Mapper96Unit option =
        match state with
        | OekaKids u -> Some u
        | _ -> None

    let currentMirror (state: MapperState) (cart: Cartridge) : NametableMirror =
        match state with
        | Nrom -> cart.Header.Mirror
        | Nsf _ -> cart.Header.Mirror
        | Uxrom _ -> cart.Header.Mirror
        | Un1rom _ -> cart.Header.Mirror
        | Axrom s -> Mapper7.mirror s
        | Cnrom _ -> cart.Header.Mirror
        | Cprom _ -> cart.Header.Mirror
        | Gxrom _ -> cart.Header.Mirror
        | IremLrog017 _ -> cart.Header.Mirror
        | Namco210 s -> s.Mirror
        | Colordreams _ -> cart.Header.Mirror
        | Camerica _ -> cart.Header.Mirror
        | Bf9096 _ -> cart.Header.Mirror
        | InlNsf _ -> cart.Header.Mirror
        | Mmc1 s
        | Mmc1a s -> Mapper1.mirror s
        | Mmc3 s -> Mapper4.mirror s
        | TxSRom _ -> cart.Header.Mirror
        | Mmc2(s, _) -> Mapper9.mirror s
        | Mmc4(s, _) -> Mapper10.mirror s
        | Vrc(s, _, _) -> Vrc.mirror s
        | Vrc1 s -> Vrc1.mirror s
        | Vrc3 _ -> cart.Header.Mirror
        | Vrc6(s, _, _, _) -> Vrc6.mirror s
        | Bandai(s, _, _) -> BandaiFcg.mirror s
        | Namcot76 _ -> cart.Header.Mirror
        | Namcot108 _ -> cart.Header.Mirror
        | Namcot3425 _ -> cart.Header.Mirror
        | Namco118 _ -> cart.Header.Mirror
        | Namcot3453(_, screenB) -> if screenB then SingleScreenUpper else SingleScreenLower
        | Namco163 _ -> cart.Header.Mirror
        | Mmc5 _ -> cart.Header.Mirror
        | Vrc7(s, _, _, _) -> Vrc7.mirror s
        | Jaleco(s, _) -> Mapper18.mirror s
        | Sunsoft(s, _, _) -> Fme7.mirrorMode s
        | Irem(s, _) -> Mapper65.mirrorMode s
        | TaitoX1005 s -> Mapper80.mirror s
        | Sunsoft4 _ -> cart.Header.Mirror
        | Sunsoft3(s, _) -> Mapper67.mirrorMode s
        | TaitoTc0190 s -> Mapper33.mirrorMode s
        | TaitoTc0690 s -> Mapper33.mirrorMode s
        | JalecoJf13 _ -> cart.Header.Mirror
        | JalecoJfxx _ -> cart.Header.Mirror
        | JalecoJf11 _ -> cart.Header.Mirror
        | Sunsoft1 _ -> cart.Header.Mirror
        | IremTamS1 s -> Mapper97.mirrorMode s
        | CnromProtect _ -> cart.Header.Mirror
        | Bandai74161 s -> Mapper70.mirrorMode s cart.Header.Mirror
        | TaitoX1017 s -> Mapper82.mirrorMode s
        | Uxrom180 _ -> cart.Header.Mirror
        | JalecoJf17 _ -> cart.Header.Mirror
        | JalecoJf19 _ -> cart.Header.Mirror
        | JalecoJf16 s -> Mapper78.mirrorMode s
        | Sunsoft2 _ -> cart.Header.Mirror
        | Sunsoft89 s -> Mapper89.mirror s
        | OekaKids _ -> cart.Header.Mirror
        | Nina001 _
        | Bnrom _ -> cart.Header.Mirror
        | Action52 s -> Mapper228.mirrorMode s
        | Action53 s -> Mapper28.mirrorMode s
        | IremG101 s -> Mapper32.mirrorMode s

    let prgBankOffsets (state: MapperState) (cart: Cartridge) : int[] =
        match state with
        | Nrom -> Mapper0.prgBankOffsets cart
        | Nsf s -> MapperNsf.prgBankOffsets s cart
        | Uxrom s -> Mapper2.prgBankOffsets s cart
        | Un1rom s -> Mapper2.prgBankOffsets s cart
        | Axrom s -> Mapper7.prgBankOffsets s cart
        | Cnrom _ -> Mapper3.prgBankOffsets cart
        | Cprom _ -> Mapper0.prgBankOffsets cart
        | Gxrom s -> Mapper66.prgBankOffsets s cart
        | IremLrog017 s -> Mapper77.prgBankOffsets s cart
        | Namco210 s -> Mapper210.prgBankOffsets s cart
        | Colordreams s -> Mapper11.prgBankOffsets s cart
        | Camerica s -> Mapper71.prgBankOffsets s cart
        | Bf9096 s -> Mapper232.prgBankOffsets s cart
        | InlNsf s -> Mapper31.prgBankOffsets s cart
        | Mmc1 s -> Mapper1.prgBankOffsets s cart
        | Mmc1a s -> Mapper1.prgBankOffsetsA s cart
        | Mmc3 s -> Mapper4.prgBankOffsets s cart
        | TxSRom s -> Mapper4.prgBankOffsets s cart
        | Mmc2(s, _) -> Mapper9.prgBankOffsets s cart
        | Mmc4(s, _) -> Mapper10.prgBankOffsets s cart
        | Vrc(s, _, _) -> Vrc.prgBankOffsets s cart
        | Vrc1 s -> Vrc1.prgBankOffsets s cart
        | Vrc3(s, _) -> Vrc3.prgBankOffsets s cart
        | Vrc6(s, _, _, _) -> Vrc6.prgBankOffsets s cart
        | Bandai(s, _, _) -> BandaiFcg.prgBankOffsets s cart
        | Namcot76 s -> Mapper76.prgBankOffsets s cart
        | Namcot108 s -> Mapper206.prgBankOffsets s cart
        | Namcot3425 s -> Mapper206.prgBankOffsets s cart
        | Namco118 s -> Mapper206.prgBankOffsets s cart
        | Namcot3453(s, _) -> Mapper206.prgBankOffsets s cart
        | Namco163(s, _, _) -> Namco163.prgBankOffsets s cart
        | Mmc5(s, _, _) -> Mapper5.prgBankOffsets s cart
        | Vrc7(s, _, _, _) -> Vrc7.prgBankOffsets s cart
        | Jaleco(s, _) -> Mapper18.prgBankOffsets s cart
        | Sunsoft(s, _, _) -> Fme7.prgBankOffsets s cart
        | Irem(s, _) -> Mapper65.prgBankOffsets s cart
        | TaitoX1005 s -> Mapper80.prgBankOffsets s cart
        | Sunsoft4 s -> Mapper68.prgBankOffsets s cart
        | Sunsoft3(s, _) -> Mapper67.prgBankOffsets s cart
        | TaitoTc0190 s
        | TaitoTc0690 s -> Mapper33.prgBankOffsets s cart
        | JalecoJf13 s -> Mapper86.prgBankOffsets s cart
        | JalecoJfxx _ -> Mapper87.prgBankOffsets cart
        | JalecoJf11 s -> Mapper66.prgBankOffsets s cart
        | Sunsoft1 _ -> Mapper184.prgBankOffsets cart
        | IremTamS1 s -> Mapper97.prgBankOffsets s cart
        | CnromProtect _ -> Mapper185.prgBankOffsets cart
        | Bandai74161 s -> Mapper70.prgBankOffsets s cart
        | TaitoX1017 s -> Mapper82.prgBankOffsets s cart
        | Uxrom180 s -> Mapper180.prgBankOffsets s cart
        | JalecoJf17 s -> Mapper72.prgBankOffsets s cart
        | JalecoJf19 s -> Mapper72.prgBankOffsetsJf19 s cart
        | JalecoJf16 s -> Mapper78.prgBankOffsets s cart
        | Sunsoft2 s -> Mapper93.prgBankOffsets s cart
        | Sunsoft89 s -> Mapper89.prgBankOffsets s cart
        | OekaKids u -> Mapper96.prgBankOffsets u.State cart
        | Nina001 s
        | Bnrom s -> Mapper34.prgBankOffsets s cart
        | Action52 s -> Mapper228.prgBankOffsets s cart
        | Action53 s -> Mapper28.prgBankOffsets s cart
        | IremG101 s -> Mapper32.prgBankOffsets s cart

    let prgMap (state: MapperState) (cart: Cartridge) : int[] =
        let len = cart.PrgRom.Length

        if len < 0x2000 || len % 0x2000 <> 0 then
            [||]
        else
            match state with
            | Nrom
            | Cnrom _
            | Cprom _
            | Uxrom _
            | Un1rom _
            | Bnrom _
            | Axrom _
            | Gxrom _
            | Colordreams _
            | Mmc1 _
            | Mmc1a _
            | Mmc3 _
            | TxSRom _
            | Bandai _
            | Vrc _
            | Vrc6 _
            | Vrc7 _
            | Namcot76 _
            | Namcot108 _
            | Namcot3425 _
            | Namco118 _
            | Namcot3453 _
            | Namco163 _
            | Sunsoft _
            | Jaleco _
            | Irem _
            | IremG101 _
            | Action53 _
            | TaitoTc0190 _
            | TaitoTc0690 _
            | TaitoX1005 _
            | TaitoX1017 _
            | IremLrog017 _
            | Namco210 _
            | Camerica _
            | Bf9096 _
            | Mmc2 _
            | Mmc4 _
            | Vrc1 _
            | Vrc3 _
            | Sunsoft4 _
            | Sunsoft3 _
            | JalecoJf13 _
            | JalecoJfxx _
            | JalecoJf11 _
            | Sunsoft1 _
            | IremTamS1 _
            | CnromProtect _
            | Bandai74161 _
            | Uxrom180 _
            | JalecoJf17 _
            | JalecoJf19 _
            | JalecoJf16 _
            | Sunsoft2 _
            | Sunsoft89 _
            | Nina001 _ -> prgBankOffsets state cart
            | Action52 s when Mapper228.hasPrg s -> prgBankOffsets state cart
            | Mmc5(s, _, _) when Mapper5.prgIsRomOnly s -> prgBankOffsets state cart
            | _ -> [||]

    let prgMapBanks (state: MapperState) : byte[] =
        match state with
        | Mmc3 s
        | TxSRom s -> s.Banks
        | _ -> [||]

    [<System.Runtime.CompilerServices.MethodImpl(System.Runtime.CompilerServices.MethodImplOptions.AggressiveInlining)>]
    let prgMapR67 (banks: byte[]) : int =
        if banks.Length = 8 then
#if FABLE_COMPILER
            int (FsNes.Core.FastArray.itemUnchecked 6 banks)
            ||| (int (FsNes.Core.FastArray.itemUnchecked 7 banks) <<< 8)
#else
            int (System.Buffers.Binary.BinaryPrimitives.ReadUInt16LittleEndian(System.ReadOnlySpan<byte>(banks, 6, 2)))
#endif
        else
            0

    let chrBankOffsetsInto (buf: int[]) (state: MapperState) (cart: Cartridge) : unit =
        match state with
        | Mmc3 s
        | TxSRom s -> Mapper4.chrBankOffsetsInto buf s
        | Mmc1 s
        | Mmc1a s ->
            let struct (off0, off1) = Mapper1.chrWindows s

            for i in 0..3 do
                FsNes.Core.FastArray.setUnchecked i (off0 + i * 0x400) buf
                FsNes.Core.FastArray.setUnchecked (i + 4) (off1 + i * 0x400) buf
        | Vrc(s, v, _) -> Vrc.chrBankOffsetsInto buf v s
        | Vrc1 s -> Vrc1.chrBankOffsetsInto buf s cart
        | Vrc6(s, _, _, _) -> Vrc6.chrBankOffsetsInto buf s
        | Vrc7(s, _, _, _) -> Vrc7.chrBankOffsetsInto buf s
        | Namcot76 s -> Mapper76.chrBankOffsetsInto buf s cart
        | Namcot108 s
        | Namcot3425 s -> Mapper206.chrBankOffsetsInto buf s
        | Namco118 s -> Mapper88.chrBankOffsetsInto buf s
        | Namcot3453(s, _) -> Mapper88.chrBankOffsetsInto buf s
        | Sunsoft89 s -> Mapper89.chrBankOffsetsInto buf s cart
        | OekaKids u -> u.ChrBankOffsetsInto buf
        | Namco163(s, _, _) -> Namco163.chrBankOffsetsInto buf s cart
        | Mmc2(_, latch)
        | Mmc4(_, latch) -> latch.ChrBankOffsetsInto(buf, cart.ChrRom.Length)
        | Nrom
        | Nsf _
        | Uxrom _
        | Un1rom _
        | Bnrom _
        | Axrom _
        | Camerica _
        | Bf9096 _
        | InlNsf _
        | Vrc3 _
        | IremTamS1 _
        | Uxrom180 _
        | Sunsoft2 _ ->
            for i in 0..7 do
                buf.[i] <- i * 0x400
        | Cnrom s -> Mapper3.chrBankOffsetsInto buf s cart
        | Cprom s -> Mapper13.chrBankOffsetsInto buf s
        | Gxrom s -> Mapper66.chrBankOffsetsInto buf s cart
        | IremLrog017 s -> Mapper77.chrBankOffsetsInto buf s cart
        | Namco210 s -> Mapper210.chrBankOffsetsInto buf s cart
        | Colordreams s -> Mapper11.chrBankOffsetsInto buf s cart
        | Bandai(s, _, _) -> BandaiFcg.chrBankOffsetsInto buf s cart
        | Mmc5(s, _, _) -> Mapper5.chrBankOffsetsInto buf s cart
        | Jaleco(s, _) -> Mapper18.chrBankOffsetsInto buf s cart
        | Sunsoft(s, _, _) -> Fme7.chrBankOffsetsInto buf s cart
        | Irem(s, _) -> Mapper65.chrBankOffsetsInto buf s cart
        | TaitoX1005 s -> Mapper80.chrBankOffsetsInto buf s cart
        | Sunsoft4 s -> Mapper68.chrBankOffsetsInto buf s cart
        | Sunsoft3(s, _) -> Mapper67.chrBankOffsetsInto buf s cart
        | TaitoTc0190 s
        | TaitoTc0690 s -> Mapper33.chrBankOffsetsInto buf s cart
        | JalecoJf13 s -> Mapper86.chrBankOffsetsInto buf s cart
        | JalecoJfxx s -> Mapper87.chrBankOffsetsInto buf s cart
        | JalecoJf11 s -> Mapper66.chrBankOffsetsInto buf s cart
        | Sunsoft1 s -> Mapper184.chrBankOffsetsInto buf s cart
        | CnromProtect s -> Mapper185.chrBankOffsetsInto buf s cart
        | Bandai74161 s -> Mapper70.chrBankOffsetsInto buf s cart
        | TaitoX1017 s -> Mapper82.chrBankOffsetsInto buf s cart
        | JalecoJf17 s -> Mapper72.chrBankOffsetsInto buf s cart
        | JalecoJf19 s -> Mapper72.chrBankOffsetsInto buf s cart
        | JalecoJf16 s -> Mapper78.chrBankOffsetsInto buf s cart
        | Nina001 s -> Mapper34.chrBankOffsetsInto buf s
        | Action52 s -> Mapper228.chrBankOffsetsInto buf s cart
        | Action53 s -> Mapper28.chrBankOffsetsInto buf s cart
        | IremG101 s -> Mapper32.chrBankOffsetsInto buf s cart

    let chrBankOffsets (state: MapperState) (cart: Cartridge) : int[] =
        let buf = Array.zeroCreate<int> 8
        chrBankOffsetsInto buf state cart
        buf

    let ppuDataRead (state: MapperState) : MapperState =
        match state with
        | CnromProtect s -> CnromProtect(Mapper185.ppuDataRead s)
        | _ -> state

    let ppuDataLocked (state: MapperState) : bool =
        match state with
        | CnromProtect s -> Mapper185.ppuDataLocked s
        | _ -> false

    let chrProtected (state: MapperState) : bool =
        match state with
        | CnromProtect s -> Mapper185.chrProtected s
        | _ -> false

    let prgRamBase (state: MapperState) (cart: Cartridge) : int =
        match state with
        | Mmc1 s
        | Mmc1a s when cart.PrgRam.Length = 0x8000 -> Mapper1.prgRamBase s
        | _ -> 0

    let prgRamEnabled (state: MapperState) : bool =
        match state with
        | Nrom -> true
        | Nsf _ -> true
        | Uxrom _ -> false
        | Un1rom _ -> false
        | Bnrom _ -> true
        | Axrom _ -> false
        | Cnrom _ -> false
        | Cprom _ -> false
        | Gxrom _ -> false
        | IremLrog017 _ -> false
        | Namco210 s -> Mapper210.prgRamEnabled s
        | Colordreams _ -> false
        | Camerica _ -> false
        | Bf9096 _ -> false
        | InlNsf _ -> false
        | Mmc1 s -> Mapper1.prgRamEnabled s
        | Mmc1a _ -> true
        | Mmc3 _ -> true
        | TxSRom _ -> true
        | Mmc2 _ -> false
        | Mmc4 _ -> true
        | Vrc(s, v, _) -> Vrc.prgRamEnabled v s
        | Vrc1 _ -> false
        | Vrc3 _ -> true
        | Vrc6(s, _, _, _) -> Vrc6.prgRamEnabled s
        | Bandai(s, _, _) -> BandaiFcg.prgRamEnabled s
        | Namcot76 _ -> false
        | Namcot108 _ -> false
        | Namcot3425 _ -> false
        | Namco118 _ -> false
        | Namcot3453 _ -> false
        | Namco163 _ -> true
        | Mmc5 _ -> true
        | Vrc7(s, _, _, _) -> Vrc7.prgRamEnabled s
        | Jaleco _ -> true
        | Sunsoft(s, _, _) -> Fme7.ramEnabled s
        | Irem _ -> false
        | Sunsoft3 _ -> false
        | TaitoTc0190 _
        | TaitoTc0690 _ -> false
        | JalecoJf13 _ -> false
        | IremG101 _ -> false
        | JalecoJfxx _ -> false
        | JalecoJf11 _ -> false
        | Sunsoft1 _ -> false
        | IremTamS1 _ -> false
        | CnromProtect _ -> false
        | Bandai74161 _ -> false
        | TaitoX1017 _ -> false
        | Uxrom180 _ -> false
        | JalecoJf17 _ -> false
        | JalecoJf19 _ -> false
        | JalecoJf16 _ -> false
        | Sunsoft2 _ -> false
        | Sunsoft89 _ -> false
        | OekaKids _ -> false
        | Nina001 _ -> true
        | Action52 _ -> false
        | Action53 _ -> false
        | TaitoX1005 _ -> false
        | Sunsoft4 s -> Mapper68.prgRamEnabled s

#if !FABLE_COMPILER
    let plainPrgRamAt (state: MapperState) (cart: Cartridge) (chrRamSize: int) : int =
        let start =
            match state with
            | Mmc5(s, _, _) -> (s.PrgRamBank % max 1 (cart.PrgRam.Length / 0x2000)) * 0x2000
            | _ -> prgRamBase state cart

        let blocked =
            match state with
            | Mmc5(s, _, _) -> not (Mapper5.prgRamWritable s)
            | Mmc1 s when Mapper1.isSnrom cart chrRamSize ->
                Mapper1.snromA12Matters s || Mapper1.snromChrDisablesRam s false
            | _ -> false

        if
            plainPrgRamBand state
            && prgRamEnabled state
            && not blocked
            && start + 0x2000 <= cart.PrgRam.Length
        then
            start
        else
            -1

    let plainPrgRamFrom (ramAt: int) : int = if ramAt >= 0 then 0x6000 else 0x10000

    [<Literal>]
    let RamWindow = -0x2000

    let quietMap (state: MapperState) (cart: Cartridge) (map: int[]) : int[] =
        match state with
        | Mmc5(s, _, _) when map.Length = 0 && cart.PrgRam.Length > 0 && cart.PrgRom.Length >= 0x2000 ->
            let banks = cart.PrgRom.Length / 0x2000

            Array.init 4 (fun w ->
                let struct (isRom, bank) = Mapper5.prgWindow s w
                if isRom then (bank % banks) * 0x2000 else RamWindow)
        | _ -> map

    let quietRomFrom (map: int[]) : int =
        0x8000 + 0x2000 * (1 + System.Array.LastIndexOf(map, RamWindow))

#endif
    let prgWriteKind (state: MapperState) (address: uint16) (value: byte) : PrgWrite =
        match state with
        | Mmc3 s when address < 0xA000us ->
            if address &&& 1us = 0us then
                let changed = s.BankSelect ^^^ value

                if changed = 0uy then PrgWrite.Same
                elif changed &&& 0x80uy <> 0uy then PrgWrite.Other
                elif changed &&& 0x40uy <> 0uy then PrgWrite.Moves
                else PrgWrite.Keeps
            else
                let slot = int (s.BankSelect &&& 0x07uy)

                if s.Banks.[slot] = value then PrgWrite.Same
                elif slot < 6 then PrgWrite.Other
                else PrgWrite.Moves
        | Sunsoft(s, _, _) when address < 0xC000us ->
            if address < 0xA000us then
                if s.Command = (int value &&& 0x0F) then
                    PrgWrite.Same
                else
                    PrgWrite.Keeps
            elif s.Command >= 9 && s.Command <= 11 then
                if s.Prg.[s.Command - 9] = (value &&& 0x3Fuy) then
                    PrgWrite.Same
                else
                    PrgWrite.Moves
            elif s.Command < 8 && s.Chr.[s.Command] = value then
                PrgWrite.Same
            else
                PrgWrite.Other
        | Mmc1 s
        | Mmc1a s ->
            if value &&& 0x80uy <> 0uy then
                if s.Control &&& 0x0Cuy = 0x0Cuy then
                    PrgWrite.Keeps
                else
                    PrgWrite.Other
            elif s.ShiftCount < 4 then
                PrgWrite.Keeps
            elif address >= 0xE000us then
                PrgWrite.Moves
            else
                PrgWrite.Other
        | Sunsoft4 s when address >= 0xF000us ->
            if s.PrgRam <> (value &&& 0x10uy <> 0uy) then PrgWrite.Other
            elif s.PrgBank = (value &&& 0x0Fuy) then PrgWrite.Same
            else PrgWrite.Moves
        | Vrc6(s, _, _, _) ->
            match Vrc.regGroup address with
            | 0x8000 ->
                if s.Prg16 = (int value &&& 0x0F) then
                    PrgWrite.Same
                else
                    PrgWrite.Moves
            | 0xC000 ->
                if s.Prg8 = (int value &&& 0x1F) then
                    PrgWrite.Same
                else
                    PrgWrite.Moves
            | _ -> PrgWrite.Other
        | Namco163(s, _, _) when address >= 0xE000us && address < 0xF800us ->
            let slot = (int address - 0xE000) >>> 11
            let changed = s.Prg.[slot] ^^^ value

            if changed = 0uy then
                PrgWrite.Same
            elif slot = 0 && changed &&& 0x40uy <> 0uy then
                PrgWrite.Other
            else
                PrgWrite.Moves
        | Vrc(s, v, _) ->
            if Vrc.holds v s address value then PrgWrite.Same
            elif Vrc.movesPrg v s address value then PrgWrite.Moves
            else PrgWrite.Other
        | Vrc7(s, v, _, _) ->
            if Vrc7.holds v s address value then PrgWrite.Same
            elif Vrc7.movesPrg v address then PrgWrite.Moves
            else PrgWrite.Other
        | Vrc1 s ->
            let bank = int value &&& 0x0F

            match Vrc.regGroup address with
            | 0x8000 when s.Prg8000 = bank -> PrgWrite.Same
            | 0xA000 when s.PrgA000 = bank -> PrgWrite.Same
            | 0xC000 when s.PrgC000 = bank -> PrgWrite.Same
            | 0x8000
            | 0xA000
            | 0xC000 -> PrgWrite.Moves
            | _ -> PrgWrite.Other
        | Vrc3(s, _) when address >= 0xF000us ->
            if s.Prg16 = (int value &&& 0x07) then
                PrgWrite.Same
            else
                PrgWrite.Moves
        | Mmc2(s, _) when Vrc.regGroup address = 0xA000 ->
            if s.PrgBank = (int value &&& 0x0F) then
                PrgWrite.Same
            else
                PrgWrite.Moves
        | Mmc4(s, _) when Vrc.regGroup address = 0xA000 ->
            if s.PrgBank = (int value &&& 0x0F) then
                PrgWrite.Same
            else
                PrgWrite.Moves
        | Uxrom _
        | Un1rom _ -> PrgWrite.Moves
        | _ -> PrgWrite.Other

    let applyFme7IrqWrite (state: MapperState) (addr: uint16) (value: byte) : unit =
        match state with
        | Sunsoft(s, irq, _) when (int addr &&& 0xE000) = 0xA000 ->
            match s.Command with
            | 0xD -> irq.SetControl value
            | 0xE -> irq.SetCounterLo value
            | 0xF -> irq.SetCounterHi value
            | _ -> ()
        | _ -> ()

    let applyNsfAudioWrite (state: MapperState) (addr: uint16) (value: byte) : unit =
        match state with
        | Nsf s -> MapperNsf.writeAudio s addr value
        | _ -> ()

    let applyFme75BAudioWrite (state: MapperState) (addr: uint16) (value: byte) : unit =
        match state with
        | Sunsoft(_, _, audio) -> audio.Write(addr, value)
        | _ -> ()

    let sunsoftRead6000 (state: MapperState) (cart: Cartridge) (addr: uint16) : byte voption =
        match state with
        | Sunsoft(s, _, _) ->
            if Fme7.isRamMode s then
                if Fme7.ramEnabled s then
                    ValueSome cart.PrgRam.[int (addr - 0x6000us)]
                else
                    ValueSome 0xFFuy
            else
                ValueSome(Fme7.read6000Rom s cart addr)
        | _ -> ValueNone

    let taitoX1005Read (state: MapperState) (cart: Cartridge) (addr: uint16) : byte voption =
        match state with
        | TaitoX1005 s ->
            let a = int addr

            if a >= 0x7F00 && a <= 0x7FFF && Mapper80.ramAccessible s then
                ValueSome cart.PrgRam.[Mapper80.ramIndex addr]
            else
                ValueSome 0xFFuy
        | TaitoX1017 s ->
            let region = Mapper82.ramRegion addr

            if region >= 0 && Mapper82.ramUnlocked s region then
                ValueSome cart.PrgRam.[Mapper82.ramIndex addr]
            else
                ValueSome 0xFFuy
        | _ -> ValueNone

    let applyTaitoX1005Write (state: MapperState) (cart: Cartridge) (addr: uint16) (value: byte) : MapperState voption =
        match state with
        | TaitoX1005 s ->
            let a = int addr

            if a >= 0x7EF0 && a <= 0x7EFF then
                ValueSome(TaitoX1005(Mapper80.write s addr value))
            elif a >= 0x7F00 && a <= 0x7FFF then
                if Mapper80.ramAccessible s then
                    cart.PrgRam.[Mapper80.ramIndex addr] <- value

                ValueSome state
            else
                ValueSome state
        | TaitoX1017 s ->
            let a = int addr

            if a >= 0x7EF0 && a <= 0x7EFF then
                ValueSome(TaitoX1017(Mapper82.write s addr value))
            else
                let region = Mapper82.ramRegion addr

                if region >= 0 && Mapper82.ramUnlocked s region then
                    cart.PrgRam.[Mapper82.ramIndex addr] <- value

                ValueSome state
        | _ -> ValueNone

    let applyRegBand6000Write (state: MapperState) (addr: uint16) (value: byte) : MapperState voption =
        match state with
        | JalecoJf13 s -> ValueSome(JalecoJf13(Mapper86.write s addr value))
        | JalecoJfxx s -> ValueSome(JalecoJfxx(Mapper87.write s value))
        | JalecoJf11 _ ->
            ValueSome(
                JalecoJf11
                    { PrgBank = (int value >>> 4) &&& 0x03
                      ChrBank = int value &&& 0x0F }
            )
        | Sunsoft1 s -> ValueSome(Sunsoft1(Mapper184.write s value))
        | _ -> ValueNone

    let applyNina001Write (state: MapperState) (addr: uint16) (value: byte) : MapperState voption =
        match state with
        | Nina001 s when addr >= 0x7FFDus -> ValueSome(Nina001(Mapper34.write s addr value))
        | _ -> ValueNone
