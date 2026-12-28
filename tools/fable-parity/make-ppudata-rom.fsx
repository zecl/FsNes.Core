// $2007 を電源投入直後の状態から読む合成 ROM を作る（初期値からの時刻の差が JS で負になり、
// $2007 の read がすべて無視されていた。nestest も stackwrap も $2007 を読まないので拾えなかった）。
// vblank を 2 回待ってから（電源投入直後の $2006 の書き込みは無視されるため）、CHR-RAM の $0000 に $AB を書き、
// 番地を戻して 2 回読む。1 回目は遅延バッファ、2 回目で A=$AB になる。読みが無視されると A は open bus の $00
// 使い方: dotnet fsi tools/fable-parity/make-ppudata-rom.fsx <out.nes>
#load "nrom.fsx"

Nrom.write
    [ 0x2cuy
      0x02uy
      0x20uy // C000: BIT $2002
      0x10uy
      0xfbuy // C003: BPL $C000
      0x2cuy
      0x02uy
      0x20uy // C005: BIT $2002
      0x10uy
      0xfbuy // C008: BPL $C005
      0xa9uy
      0x00uy // C00A: LDA #$00
      0x8duy
      0x06uy
      0x20uy // C00C: STA $2006
      0x8duy
      0x06uy
      0x20uy // C00F: STA $2006
      0xa9uy
      0xabuy // C012: LDA #$AB
      0x8duy
      0x07uy
      0x20uy // C014: STA $2007
      0xa9uy
      0x00uy // C017: LDA #$00
      0x8duy
      0x06uy
      0x20uy // C019: STA $2006
      0x8duy
      0x06uy
      0x20uy // C01C: STA $2006
      0xaduy
      0x07uy
      0x20uy // C01F: LDA $2007
      0xaduy
      0x07uy
      0x20uy // C022: LDA $2007
      0x85uy
      0x00uy // C025: STA $00
      0x4cuy
      0x25uy
      0xc0uy ] // C027: JMP $C025
