// scan.fsx の回帰試験。使い方: dotnet fsi tools/core-comments/test.fsx
#load "../common.fsx"
#load "scan.fsx"

open Common

let q3 = "\"\"\""

let cases =
    [ "行のコメント", "let a = 1 // x\nlet b = 2", [ "// x" ]
      "入れ子のブロック", "(* a (* b *) c *) 1", [ "(* a (* b *) c *)" ]
      "演算子の (*)", "List.fold (*) 1", []
      "文字列の中", "\"http://x (* y *)\" // z", [ "// z" ]
      "エスケープした引用符", "\"a\\\" // b\"", []
      "逐語的文字列", "@\"a\\\" // c", [ "// c" ]
      "逐語的文字列の二重の引用符", "@\"a\"\" // b\"", []
      "三重引用", q3 + "a \" // b" + q3 + " // c", [ "// c" ]
      "文字の引用符", "'\"' // a", [ "// a" ]
      "二重のバッククォート", "let ``a // b`` = 1", []
      "補間式のブロック", "$\"{(* real comment *) 1}\"", [ "(* real comment *)" ]
      "補間の本文", "$\"// {x} (* y *)\"", []
      "補間のエスケープした波括弧", "$\"{{ (* a *) }}\"", []
      "エスケープと補間式が続く", "$\"{{{(* a *) 1}}}\" // b", [ "(* a *)"; "// b" ]
      "補間式の中の文字列", "$\"{f \"// a\"}\" // b", [ "// b" ]
      "補間式の中のレコード", "$\"{ {| A = 1 |}.A } // a\" // b", [ "// b" ]
      "補間付きの逐語的文字列", "$@\"a\\{x}\" // b", [ "// b" ]
      "@ が先の補間", "@$\"a\\{(* a *) x}\"", [ "(* a *)" ]
      "補間付きの三重引用の本文", "$" + q3 + "quoted \" // string only" + q3, []
      "補間付きの三重引用の式", "$" + q3 + "\" {x // a\n} // b" + q3 + " // c", [ "// a"; "// c" ]
      "$$ の 1 つの波括弧は本文", "$$" + q3 + "{ (* a *) } // b" + q3, []
      "$$ の式", "$$" + q3 + "{ {{(* a *) x}} } // b" + q3 + " // c", [ "(* a *)"; "// c" ] ]

main (fun () ->
    let fails =
        [ for name, src, want in cases do
              let got = [ for a, b in Scan.comments src -> src.Substring(a, b - a) ]

              if got <> want then
                  $"NG   {name}: 期待 %A{want} 実際 %A{got}" ]

    for f in fails do
        printfn "%s" f

    if fails.IsEmpty then
        printfn $"ok   コメントの字句処理 {cases.Length} 件"
        0
    else
        1)
