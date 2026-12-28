// SP を $00↔$FF で跨がせる合成 ROM を作る（push8/pop8 の SP±1 wrap を harness に踏ませる用）。
// 末尾の BRK で割り込みの push にも SP wrap を踏ませる。IRQ ベクタが $C000 なので、全体が無限に回る。
// 使い方: dotnet fsi tools/fable-parity/make-stackwrap-rom.fsx <out.nes>
#load "nrom.fsx"

Nrom.write
    [ 0xa2uy
      0x00uy // LDX #$00
      0x9auy // TXS        ; SP=00
      0x48uy // PHA        ; SP 00→FF（下方向 wrap・Execute.push8）
      0x48uy // PHA        ; SP FF→FE
      0xa2uy
      0xffuy // LDX #$FF
      0x9auy // TXS        ; SP=FF
      0x68uy // PLA        ; SP FF→00（上方向 wrap・Execute.pop8）
      0x68uy // PLA        ; SP 00→01
      0x00uy ] // BRK        ; SP 01→…（Interrupt.service の push 経路・ベクタ→$C000）
