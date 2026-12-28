namespace FsNes.Core.Mapper

type Vrc7AudioFull =
    { Custom: byte[]
      ChFnum: int[]
      ChBlock: int[]
      ChInst: int[]
      ChVol: int[]
      ChKeyOn: bool[]
      ChSustain: bool[]
      OpPhase: int[]
      OpEnv: int[]
      OpEgState: int[]
      ModFb0: int[]
      ModFb1: int[]
      Addr: int
      Divider: int
      Level: int
      Silence: bool }

type Vrc7Audio() =


    static let mulTable = [| 1; 2; 4; 6; 8; 10; 12; 14; 16; 18; 20; 20; 24; 24; 30; 30 |]

    static let logsinTable =
        Array.init 256 (fun i ->
            let s = sin ((float i + 0.5) * System.Math.PI / 512.0)
            int (-(log s) / log 2.0 * 256.0 + 0.5))

    static let expTable =
        Array.init 256 (fun i -> int ((2.0 ** (float i / 256.0)) * 1024.0 + 0.5) - 1024)

    static let patchRom =
        [| [| 0x03uy; 0x21uy; 0x05uy; 0x06uy; 0xE8uy; 0x81uy; 0x42uy; 0x27uy |]
           [| 0x13uy; 0x41uy; 0x14uy; 0x0Duy; 0xD8uy; 0xF6uy; 0x23uy; 0x12uy |]
           [| 0x11uy; 0x11uy; 0x08uy; 0x08uy; 0xFAuy; 0xB2uy; 0x20uy; 0x12uy |]
           [| 0x31uy; 0x61uy; 0x0Cuy; 0x07uy; 0xA8uy; 0x64uy; 0x61uy; 0x27uy |]
           [| 0x32uy; 0x21uy; 0x1Euy; 0x06uy; 0xE1uy; 0x76uy; 0x01uy; 0x28uy |]
           [| 0x02uy; 0x01uy; 0x06uy; 0x00uy; 0xA3uy; 0xE2uy; 0xF4uy; 0xF4uy |]
           [| 0x21uy; 0x61uy; 0x1Duy; 0x07uy; 0x82uy; 0x81uy; 0x11uy; 0x07uy |]
           [| 0x23uy; 0x21uy; 0x22uy; 0x17uy; 0xA2uy; 0x72uy; 0x01uy; 0x17uy |]
           [| 0x35uy; 0x11uy; 0x25uy; 0x00uy; 0x40uy; 0x73uy; 0x72uy; 0x01uy |]
           [| 0xB5uy; 0x01uy; 0x0Fuy; 0x0Fuy; 0xA8uy; 0xA5uy; 0x51uy; 0x02uy |]
           [| 0x17uy; 0xC1uy; 0x24uy; 0x07uy; 0xF8uy; 0xF8uy; 0x22uy; 0x12uy |]
           [| 0x71uy; 0x23uy; 0x11uy; 0x06uy; 0x65uy; 0x74uy; 0x18uy; 0x16uy |]
           [| 0x01uy; 0x02uy; 0xD3uy; 0x05uy; 0xC9uy; 0x95uy; 0x03uy; 0x02uy |]
           [| 0x61uy; 0x63uy; 0x0Cuy; 0x00uy; 0x94uy; 0xC0uy; 0x33uy; 0xF6uy |]
           [| 0x21uy; 0x72uy; 0x0Duy; 0x00uy; 0xC1uy; 0xD5uy; 0x56uy; 0x06uy |] |]


    let custom = Array.zeroCreate<byte> 8
    let chFnum = Array.zeroCreate<int> 6
    let chBlock = Array.zeroCreate<int> 6
    let chInst = Array.zeroCreate<int> 6
    let chVol = Array.zeroCreate<int> 6
    let chKeyOn = Array.zeroCreate<bool> 6
    let chSustain = Array.zeroCreate<bool> 6
    let opPhase = Array.zeroCreate<int> 12
    let opEnv = Array.create 12 127
    let opEgState = Array.zeroCreate<int> 12
    let modFb0 = Array.zeroCreate<int> 6
    let modFb1 = Array.zeroCreate<int> 6
    let mutable addr = 0
    let mutable divider = 0
    let mutable level = 0
    let mutable silence = false


    let patchByte (inst: int) (i: int) : int =
        if inst = 0 then
            int custom.[i]
        else
            int patchRom.[inst - 1].[i]

    let expLookup (x: int) : int =
        let x = max 0 x
        ((expTable.[x &&& 0xFF] + 1024) <<< 1) >>> (x >>> 8)

    let operatorOut (phase: int) (atten: int) (modulation: int) (half: bool) : int =
        let p = (phase + modulation) &&& 0x3FFFF
        let sinIndex = (p >>> 8) &&& 0x3FF
        let quarter = sinIndex &&& 0xFF
        let mirror = sinIndex &&& 0x100 <> 0
        let negate = sinIndex &&& 0x200 <> 0
        let logs = logsinTable.[if mirror then 255 - quarter else quarter]
        let mag = expLookup (logs + atten * 16)

        if negate then
            if half then 0 else -mag
        else
            mag

    let advanceEnv (op: int) (ar: int) (dr: int) (sl: int) (rr: int) (keyOn: bool) : unit =
        let slLevel = sl * 8

        match opEgState.[op] with
        | 0 ->
            if keyOn then
                opEgState.[op] <- 1
        | 1 ->
            opEnv.[op] <- opEnv.[op] - (ar + 1)

            if opEnv.[op] <= 0 then
                opEnv.[op] <- 0
                opEgState.[op] <- 2
        | 2 ->
            opEnv.[op] <- opEnv.[op] + (dr + 1)

            if opEnv.[op] >= slLevel then
                opEnv.[op] <- slLevel
                opEgState.[op] <- 3
        | 3 ->
            if not keyOn then
                opEgState.[op] <- 4
        | _ ->
            opEnv.[op] <- opEnv.[op] + (rr + 1)

            if opEnv.[op] >= 127 then
                opEnv.[op] <- 127
                opEgState.[op] <- 0

    let updateSample () : unit =
        let mutable acc = 0

        for ch in 0..5 do
            let inst = chInst.[ch]
            let modOp = ch * 2
            let carOp = ch * 2 + 1
            let fnum = chFnum.[ch]
            let block = chBlock.[ch]
            let modMul = mulTable.[patchByte inst 0 &&& 0x0F]
            let carMul = mulTable.[patchByte inst 1 &&& 0x0F]
            let phaseInc (mul: int) = ((fnum <<< block) * mul) >>> 1
            opPhase.[modOp] <- (opPhase.[modOp] + phaseInc modMul) &&& 0x3FFFF
            opPhase.[carOp] <- (opPhase.[carOp] + phaseInc carMul) &&& 0x3FFFF
            let modAr = patchByte inst 4 >>> 4
            let modDr = patchByte inst 4 &&& 0x0F
            let modSl = patchByte inst 6 >>> 4
            let modRr = patchByte inst 6 &&& 0x0F
            let carAr = patchByte inst 5 >>> 4
            let carDr = patchByte inst 5 &&& 0x0F
            let carSl = patchByte inst 7 >>> 4
            let carRr = patchByte inst 7 &&& 0x0F
            advanceEnv modOp modAr modDr modSl modRr chKeyOn.[ch]
            advanceEnv carOp carAr carDr carSl carRr chKeyOn.[ch]
            let modTl = patchByte inst 2 &&& 0x3F
            let fb = patchByte inst 3 &&& 0x07
            let fbMod = if fb = 0 then 0 else (modFb0.[ch] + modFb1.[ch]) <<< fb
            let modOutput = operatorOut opPhase.[modOp] (opEnv.[modOp] + modTl) fbMod false
            modFb1.[ch] <- modFb0.[ch]
            modFb0.[ch] <- modOutput
            let carAtten = opEnv.[carOp] + chVol.[ch] * 8
            let carOutput = operatorOut opPhase.[carOp] carAtten (modOutput >>> 1) false

            if opEgState.[carOp] <> 0 then
                acc <- acc + carOutput

        level <- if silence then 0 else acc >>> 7


    member _.SetAddr(value: byte) : unit = addr <- int value

    member _.WriteData(value: byte) : unit =
        match addr with
        | a when a >= 0x00 && a <= 0x07 -> custom.[a] <- value
        | a when a >= 0x10 && a <= 0x15 -> chFnum.[a - 0x10] <- (chFnum.[a - 0x10] &&& 0x100) ||| int value
        | a when a >= 0x20 && a <= 0x25 ->
            let ch = a - 0x20
            chFnum.[ch] <- (chFnum.[ch] &&& 0xFF) ||| ((int value &&& 0x01) <<< 8)
            chBlock.[ch] <- (int value >>> 1) &&& 0x07
            chSustain.[ch] <- value &&& 0x20uy <> 0uy
            let keyOn = value &&& 0x10uy <> 0uy

            if keyOn && not chKeyOn.[ch] then
                opEgState.[ch * 2] <- 1
                opEgState.[ch * 2 + 1] <- 1
                opPhase.[ch * 2] <- 0
                opPhase.[ch * 2 + 1] <- 0
                modFb0.[ch] <- 0
                modFb1.[ch] <- 0
            elif (not keyOn) && chKeyOn.[ch] then
                opEgState.[ch * 2] <- 4
                opEgState.[ch * 2 + 1] <- 4

            chKeyOn.[ch] <- keyOn
        | a when a >= 0x30 && a <= 0x35 ->
            let ch = a - 0x30
            chInst.[ch] <- (int value >>> 4) &&& 0x0F
            chVol.[ch] <- int value &&& 0x0F
        | _ -> ()

    member _.TickCpuCycle() : unit =
        divider <- divider + 1

        if divider >= 72 then
            divider <- 0
            updateSample ()

    member _.SetSilence(on: bool) : unit = silence <- on

    member _.Level: int = if silence then 0 else level

    member _.FullSnapshot() : Vrc7AudioFull =
        { Custom = Array.copy custom
          ChFnum = Array.copy chFnum
          ChBlock = Array.copy chBlock
          ChInst = Array.copy chInst
          ChVol = Array.copy chVol
          ChKeyOn = Array.copy chKeyOn
          ChSustain = Array.copy chSustain
          OpPhase = Array.copy opPhase
          OpEnv = Array.copy opEnv
          OpEgState = Array.copy opEgState
          ModFb0 = Array.copy modFb0
          ModFb1 = Array.copy modFb1
          Addr = addr
          Divider = divider
          Level = level
          Silence = silence }

    member _.Restore(f: Vrc7AudioFull) : unit =
        Array.blit f.Custom 0 custom 0 (min f.Custom.Length 8)
        Array.blit f.ChFnum 0 chFnum 0 (min f.ChFnum.Length 6)
        Array.blit f.ChBlock 0 chBlock 0 (min f.ChBlock.Length 6)
        Array.blit (Array.map (fun i -> i &&& 0x0F) f.ChInst) 0 chInst 0 (min f.ChInst.Length 6)
        Array.blit f.ChVol 0 chVol 0 (min f.ChVol.Length 6)
        Array.blit f.ChKeyOn 0 chKeyOn 0 (min f.ChKeyOn.Length 6)
        Array.blit f.ChSustain 0 chSustain 0 (min f.ChSustain.Length 6)
        Array.blit f.OpPhase 0 opPhase 0 (min f.OpPhase.Length 12)
        Array.blit f.OpEnv 0 opEnv 0 (min f.OpEnv.Length 12)
        Array.blit f.OpEgState 0 opEgState 0 (min f.OpEgState.Length 12)
        Array.blit f.ModFb0 0 modFb0 0 (min f.ModFb0.Length 6)
        Array.blit f.ModFb1 0 modFb1 0 (min f.ModFb1.Length 6)
        addr <- f.Addr
        divider <- f.Divider
        level <- f.Level
        silence <- f.Silence
