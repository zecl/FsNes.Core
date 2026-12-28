namespace FsNes.Core.Emulator

[<Struct>]
type OamSprite =
    { X: int
      Y: int
      Tile: byte
      Attr: byte }

module OamView =

    let sprite (machine: NesMachine) (index: int) : OamSprite =
        let oam = (NesMachine.ppu machine).Oam
        let b = (index &&& 63) * 4

        { Y = int oam.[b] + 1
          Tile = oam.[b + 1]
          Attr = oam.[b + 2]
          X = int oam.[b + 3] }

    let sprites (machine: NesMachine) : OamSprite[] = Array.init 64 (sprite machine)
