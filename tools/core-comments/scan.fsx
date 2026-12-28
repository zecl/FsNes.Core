// F# のソースから // と (* *) のコメントを拾う。文字列の本文は飛ばし、補間式（{ } の中）はコードとして読む
open System
open System.Text.RegularExpressions

let private charLiteral = Regex @"\G'(\\.[^']*|[^\\'])'"
let private stringStart = Regex "\\G([$@]*)(\"\"\"|\")"

/// コメントの始まりと終わり。終わりは // なら改行の手前、(* なら *) の後ろ
let comments (src: string) =
    let hits = ResizeArray<int * int>()

    let startsAt (i: int) (token: string) =
        String.CompareOrdinal(src, i, token, 0, token.Length) = 0

    let after (from: int) (token: string) =
        match src.IndexOf(token, min from src.Length, StringComparison.Ordinal) with
        | -1 -> src.Length
        | at -> at + token.Length

    let lineEnd (i: int) =
        match src.IndexOf('\n', i) with
        | -1 -> src.Length
        | at -> at

    let rec blockEnd depth i =
        if depth = 0 || i >= src.Length then min i src.Length
        elif startsAt i "(*" then blockEnd (depth + 1) (i + 2)
        elif startsAt i "*)" then blockEnd (depth - 1) (i + 2)
        else blockEnd depth (i + 1)

    /// closing が 0 ならファイルの終わりまで、1 以上なら補間式を閉じる } の並びの後ろまで読む
    let rec code closing from =
        let mutable i = from
        let mutable depth = 0
        let mutable fin = false

        while not fin && i < src.Length do
            let str = stringStart.Match(src, i)

            if str.Success then
                i <- text str
            elif startsAt i "//" then
                let e = lineEnd i
                hits.Add(i, e)
                i <- e
            elif startsAt i "(*" && not (startsAt i "(*)") then
                let e = blockEnd 1 (i + 2)
                hits.Add(i, e)
                i <- e
            elif startsAt i "``" then
                i <- after (i + 2) "``"
            elif closing > 0 && depth = 0 && startsAt i (String('}', closing)) then
                i <- i + closing
                fin <- true
            else
                if src[i] = '{' then
                    depth <- depth + 1
                elif src[i] = '}' then
                    depth <- depth - 1

                let c = charLiteral.Match(src, i)
                i <- i + (if c.Success then c.Length else 1)

        i

    and text (start: Match) =
        let prefix = start.Groups[1].Value
        let verbatim = prefix.Contains '@'
        let dollars = prefix |> Seq.filter ((=) '$') |> Seq.length
        // @"""… は、逐語的文字列の @" と、中の "" の並び
        let triple = not verbatim && start.Groups[2].Length = 3
        let mutable i = start.Index + prefix.Length + (if triple then 3 else 1)
        let mutable fin = false

        while not fin && i < src.Length do
            if triple && startsAt i "\"\"\"" then
                i <- i + 3
                fin <- true
            elif verbatim && startsAt i "\"\"" then
                i <- i + 2
            elif not triple && src[i] = '"' then
                i <- i + 1
                fin <- true
            elif not triple && not verbatim && src[i] = '\\' then
                i <- i + 2
            elif dollars > 0 && src[i] = '{' then
                let mutable run = 1

                while i + run < src.Length && src[i + run] = '{' do
                    run <- run + 1

                i <- i + run
                let opens = if dollars = 1 then run % 2 = 1 else run >= dollars

                if opens then
                    i <- code dollars i
            else
                i <- i + 1

        min i src.Length

    code 0 0 |> ignore
    List.ofSeq hits
