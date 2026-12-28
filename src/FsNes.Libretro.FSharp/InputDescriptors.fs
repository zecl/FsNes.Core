namespace FsNes.Libretro.FSharp

#nowarn "9"

open System.Runtime.InteropServices
open Microsoft.FSharp.NativeInterop

module InputDescriptors =
    let private buttons =
        [| RetroConst.IdJoypadUp, "D-Pad Up"
           RetroConst.IdJoypadDown, "D-Pad Down"
           RetroConst.IdJoypadLeft, "D-Pad Left"
           RetroConst.IdJoypadRight, "D-Pad Right"
           RetroConst.IdJoypadB, "B"
           RetroConst.IdJoypadA, "A"
           RetroConst.IdJoypadSelect, "Select"
           RetroConst.IdJoypadStart, "Start" |]

    // RetroArch は名前のポインタをゲームを閉じるまで持ち続けるので、文字列は解放しない。
    let private table =
        let names =
            buttons |> Array.map (fun (id, name) -> id, Marshal.StringToHGlobalAnsi name)

        [| for port in 0u .. 1u do
               for id, name in names do
                   let mutable d = RetroInputDescriptor()
                   d.port <- port
                   d.device <- RetroConst.DeviceJoypad
                   d.id <- id
                   d.description <- name
                   d

           RetroInputDescriptor() |]

    let send (cb: RetroEnvironmentFn) : unit =
        use p = fixed table

        cb.Invoke(RetroConst.EnvSetInputDescriptors, NativePtr.toNativeInt p) |> ignore
