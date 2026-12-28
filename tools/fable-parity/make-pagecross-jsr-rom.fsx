// ページをまたぐ読み出しのすぐ後に JSR を置く合成 ROM を作る（またいだ 1 サイクルが次の JSR に残り、
// JS で 6 が 7 になっていた。nestest にはこの並びが無いので拾えなかった）。
// 使い方: dotnet fsi tools/fable-parity/make-pagecross-jsr-rom.fsx <out.nes>
#load "nrom.fsx"

Nrom.write (
    [ 0xa2uy
      0x01uy // C000: LDX #$01
      0xbduy
      0xffuy
      0xc0uy // C002: LDA $C0FF,X
      0x20uy
      0x20uy
      0xc0uy // C005: JSR $C020
      0x4cuy
      0x02uy
      0xc0uy ] // C008: JMP $C002
    @ List.replicate 21 0xeauy
    @ [ 0x60uy ] // C020: RTS
)
