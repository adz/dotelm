/// Reading the settings that a program's `main` takes.
module DotElm.Tests.SettingsTests

open DotElm.Start
open Xunit

let private given text variables = { File = "settings.json"; Text = text; Variables = variables }
let private port = [ Reading.wanted "stopPort : Int" ]
let private read wanted text variables = Reading.values wanted (given text variables)

[<Fact>]
let ``the environment wins over the file, and an empty variable is none`` () =
    let file = Some """{ "stopPort": 1 }"""
    Assert.Equal(Ok(Map [ "stopPort", box 2L ]), read port file [ "STOP_PORT", "2" ])
    Assert.Equal(Ok(Map [ "stopPort", box 1L ]), read port file [ "STOP_PORT", "" ])

[<Theory>]
[<InlineData("Int", "1.5")>]
[<InlineData("Int", "1e3")>]
[<InlineData("Int", "9223372036854775808")>]
[<InlineData("Int", " 1")>]
[<InlineData("Float", "1e999")>]
[<InlineData("Float", "NaN")>]
[<InlineData("Float", "1,5")>]
[<InlineData("Bool", "True")>]
[<InlineData("Bool", "1")>]
let ``a variable of another kind is refused, and its value not repeated`` (kind: string, text: string) =
    match read [ Reading.wanted $"stopPort : {kind}" ] None [ "STOP_PORT", text ] with
    | Error [ problem ] ->
        Assert.StartsWith("The environment variable SETTING_STOP_PORT must be ", problem)
        Assert.DoesNotContain(text, problem)
    | other -> failwith $"{other}"

[<Theory>]
[<InlineData("Int", "1.5")>]
[<InlineData("Int", "\"1\"")>]
[<InlineData("Int", "9223372036854775808")>]
[<InlineData("Float", "\"1\"")>]
[<InlineData("Bool", "\"true\"")>]
[<InlineData("String", "1")>]
let ``so is a value in the file`` (kind: string, value: string) =
    match read [ Reading.wanted $"stopPort : {kind}" ] (Some $"{{ \"stopPort\": {value} }}") [] with
    | Error [ problem ] -> Assert.StartsWith("stopPort in settings.json must be ", problem)
    | other -> failwith $"{other}"

[<Fact>]
let ``what is optional may be left out or null, and is still checked when given`` () =
    let wanted = [ Reading.wanted "limit : Maybe Int" ]
    Assert.Equal(Ok Map.empty, read wanted None [])
    Assert.Equal(Ok Map.empty, read wanted (Some """{ "limit": null }""") [])
    Assert.Equal(Ok(Map [ "limit", box 3L ]), read wanted (Some """{ "limit": 3 }""") [])
    Assert.True((read wanted (Some """{ "limit": "3" }""") []).IsError)

[<Fact>]
let ``a file that is not an object of settings says so`` () =
    Assert.Equal(Error [ "settings.json:2 is not JSON." ], read port (Some "{\n stopPort }") [])
    match read port (Some "[]") [] with
    | Error [ problem ] -> Assert.Contains("must be one JSON object", problem)
    | other -> failwith $"{other}"
