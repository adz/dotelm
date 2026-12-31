module DotElm.Tests.DiagnosticsTests

open DotElm.Cli
open DotElm.Cli.Sources
open DotElm.Tests.MarkedSource
open Xunit

let private equal (expected: string) (actual: string) = Assert.Equal(expected, actual)
let private typeError path range index expected found related : Diagnostic = {
    Id = $"{path}:{range.Start.Offset}:T001:{index}"
    Code = "T001"
    Path = path
    Range = range
    Expected = expected
    Found = found
    Hint = "Change this expression to match the expected type."
    Related = related
}

[<Fact>]
let ``marks are counted in code points across and UTF-16 units along`` () =
    let fixture = read "a = «1:\"😀\"» «2:b»\n«3:c\nd»"
    equal "a = \"😀\" b\nc\nd" fixture.Text
    Assert.Equal(
        { Start = { Offset = 4; Line = 1; Column = 5 }; End = { Offset = 8; Line = 1; Column = 8 } },
        fixture.Marks[1]
    )
    Assert.Equal(
        { Start = { Offset = 9; Line = 1; Column = 9 }; End = { Offset = 10; Line = 1; Column = 10 } },
        fixture.Marks[2]
    )
    Assert.Equal(
        { Start = { Offset = 11; Line = 2; Column = 1 }; End = { Offset = 14; Line = 3; Column = 2 } },
        fixture.Marks[3]
    )

[<Fact>]
let ``a whole error, as text and as JSON`` () =
    let fixture = inModule "bad : Int\nbad = «True»"
    equal "module M exposing (..)\nbad : Int\nbad = True\n" fixture.Text
    let error = typeError "M.elm" fixture.Marks[1] 0 "Int" "Bool" []
    equal
        "M.elm:3:7: T001: expected Int; found Bool. Change this expression to match the expected type.\n"
        (Diagnostics.text [ error ])
    equal
        ("""{"version":1,"diagnostics":[{"id":"M.elm:39:T001:0","code":"T001","path":"M.elm","range":{"start":{"offset":39,"line":3,"column":7},"end":{"offset":43,"line":3,"column":11}},"expected":"Int","found":"Bool","hint":"Change this expression to match the expected type.","related":[]}]}"""
         + "\n")
        (Diagnostics.json (fun _ _ -> None) [ error ])

[<Fact>]
let ``json carries the offending source line when it is known`` () =
    let fixture = inModule "bad : Int\nbad = «True»"
    let error = typeError "M.elm" fixture.Marks[1] 0 "Int" "Bool" []
    let lineAt path line = if path = "M.elm" && line = 3 then Some "bad = True" else None
    equal
        ("""{"version":1,"diagnostics":[{"id":"M.elm:39:T001:0","code":"T001","path":"M.elm","range":{"start":{"offset":39,"line":3,"column":7},"end":{"offset":43,"line":3,"column":11}},"expected":"Int","found":"Bool","hint":"Change this expression to match the expected type.","related":[],"source":"bad = True"}]}"""
         + "\n")
        (Diagnostics.json lineAt [ error ])

[<Theory>]
[<InlineData("use {} = 1\nwrong = use True\n", "T001")>]
[<InlineData("use = (\\{} -> 1) True\n", "T001")>]
[<InlineData("use =\n    let\n        {} = True\n    in\n    1\n", "T001")>]
[<InlineData("use =\n    case True of\n        {} -> 1\n", "T001")>]
[<InlineData("use record =\n    case record of\n        {} -> 1\n        _ -> 2\n", "C002")>]
let ``empty record patterns constrain the subject and cover every record`` body code =
    let text = "module A exposing (..)\n\n" + body
    let error = Libraries.errorsOf [ Libraries.source "A" text ] |> Assert.Single
    equal code error.Code

[<Fact>]
let ``no errors are still an answer`` () =
    equal "" (Diagnostics.text [])
    equal "{\"version\":1,\"diagnostics\":[]}\n" (Diagnostics.json (fun _ _ -> None) [])

let private at offset = {
    Start = { Offset = offset; Line = 1; Column = offset + 1 }
    End = { Offset = offset + 1; Line = 1; Column = offset + 2 }
}

[<Fact>]
let ``errors are ordered by path, place, code and then creation, once each`` () =
    let error path offset code index found : Diagnostic = {
        Id = $"{path}:{offset}:{code}:{index}"
        Code = code
        Path = path
        Range = at offset
        Expected = "e"
        Found = found
        Hint = ""
        Related = []
    }
    let errors = [
        error "b.elm" 0 "T001" 0 "6"
        error "a.elm" 10 "T001" 1 "4"
        error "a.elm" 10 "T001" 0 "5"
        error "a.elm" 9 "T001" 0 "2"
        error "a.elm" 10 "R001" 0 "3"
        error "B.elm" 50 "T001" 0 "1"
        error "a.elm" 9 "T001" 0 "repeated"
    ]
    let lines = (Diagnostics.text errors).Split('\n') |> Array.filter ((<>) "")
    let found =
        lines
        |> Array.map (fun line ->
            let start = line.IndexOf("found ") + 6
            line.Substring(start, 1))
    Assert.Equal<string array>([| "1"; "2"; "3"; "4"; "5"; "6" |], found)
    Assert.DoesNotContain("repeated", Diagnostics.json (fun _ _ -> None) errors)

[<Fact>]
let ``related places are in source order`` () =
    let related offset message : Related = { Path = "A.elm"; Range = at offset; Message = message }
    let error = typeError "M.elm" (at 2) 0 "Int" "Bool" [ related 9 "Second."; related 4 "First." ]
    equal
        ("M.elm:1:3: T001: expected Int; found Bool. Change this expression to match the expected type.\n"
         + "  A.elm:1:5: First.\n  A.elm:1:10: Second.\n")
        (Diagnostics.text [ error ])
    let json = Diagnostics.json (fun _ _ -> None) [ error ]
    Assert.EndsWith(
        """[{"path":"A.elm","range":{"start":{"offset":4,"line":1,"column":5},"end":{"offset":5,"line":1,"column":6}},"message":"First."},{"path":"A.elm","range":{"start":{"offset":9,"line":1,"column":10},"end":{"offset":10,"line":1,"column":11}},"message":"Second."}]}]}"""
        + "\n",
        json
    )

[<Fact>]
let ``awkward text survives JSON and stays on one line of text`` () =
    let found = "quote \" slash \\ line\nend \u0001 😀 half " + string (char 0xD83D) + "."
    let error = typeError "M.elm" (at 0) 0 "e" found []
    let json = Diagnostics.json (fun _ _ -> None) [ error ]
    let written = json.Substring(json.IndexOf("quote", System.StringComparison.Ordinal))
    let written = written.Substring(0, written.IndexOf("\",\"hint", System.StringComparison.Ordinal))
    equal "quote \\\" slash \\\\ line\\nend \\u0001 😀 half \\ud83d." written
    use parsed =
        System.Text.Json.JsonDocument.Parse(
            Diagnostics.json (fun _ _ -> None) [ { error with Found = "q\"\\\n\u0001😀" } ]
        )
    let first = parsed.RootElement.GetProperty("diagnostics").[0]
    equal "q\"\\\n\u0001😀" (first.GetProperty("found").GetString())
    let lines = (Diagnostics.text [ error ]).Split('\n') |> Array.filter ((<>) "")
    Assert.Equal(1, lines.Length)
