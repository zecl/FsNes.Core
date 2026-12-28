namespace FsNes.Core.Mapper

module Mapper118 =

    let ntSources (s: Mapper4.State) : int[] =
        let ciram b = -(b + 1)
        let chrMode = (int s.BankSelect >>> 7) &&& 1

        if chrMode = 0 then
            let nt0 = (int s.Banks.[0] >>> 7) &&& 1
            let nt1 = (int s.Banks.[1] >>> 7) &&& 1
            [| ciram nt0; ciram nt0; ciram nt1; ciram nt1 |]
        else
            let n i = (int s.Banks.[i] >>> 7) &&& 1
            [| ciram (n 2); ciram (n 3); ciram (n 4); ciram (n 5) |]
