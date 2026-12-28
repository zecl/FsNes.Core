namespace FsNes.Core.Mapper

module Mapper95 =

    let ntSources (state: Mapper206.State) : int[] =
        let ciram bank = -(bank + 1)
        let nt1 = (int state.Banks.[0] >>> 5) &&& 1
        let nt2 = (int state.Banks.[1] >>> 5) &&& 1
        [| ciram nt1; ciram nt1; ciram nt2; ciram nt2 |]
