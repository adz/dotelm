/// What native programs know about capital and small letters: tables in C of what .NET does, so that both do the same.
module DotElm.Tests.NativeLetters

open System
open System.Globalization
open System.IO
open System.Text
open Xunit

let private all = [
    for code in 0x80..0x10FFFF do
        if Rune.IsValid code then Rune code
]

/// Runs of letters that move by the same distance, every one or every second of them.
let private shifts (change: Rune -> Rune) =
    let moved = [
        for rune in all do
            let other = change rune
            if other <> rune then rune.Value, other.Value - rune.Value
    ]
    (([]: (int * int * int * int) list), moved)
    ||> List.fold (fun made (code, by) ->
        match made with
        | (first, last, _, before) :: rest when before = by && first = last && code - last <= 2 ->
            (first, code, code - last, by) :: rest
        | (first, last, step, before) :: rest when before = by && first <> last && code - last = step ->
            (first, code, step, by) :: rest
        | _ -> (code, code, 1, by) :: made)
    |> List.rev
    |> List.map (fun (first, last, step, by) -> $"{{ 0x%x{first}, 0x%x{last}, {step}, {by} }}")

let private ranges (isIn: Rune -> bool) =
    let isIn code = Rune.IsValid(code: int) && isIn (Rune code)
    (([]: (int * int) list), [ 0..0x10FFFF ])
    ||> List.fold (fun made code ->
        match made with
        | _ when not (isIn code) -> made
        | (first, last) :: rest when last = code - 1 -> (first, code) :: rest
        | _ -> (code, code) :: made)
    |> List.rev
    |> List.map (fun (first, last) -> $"{{ 0x%x{first}, 0x%x{last} }}")

/// Letters that become several, by asking for each alone.
let private longer = [
    for rune in all do
        let made = DotElm.Core.Strings.ToUpper(rune.ToString())
        if rune.IsBmp && made.Length > 1 then
            let units = [ for unit in made -> $"0x%x{int unit}" ] @ [ "0"; "0" ] |> List.take 3
            let units = String.concat ", " units
            $"{{ 0x%x{rune.Value}, {units} }}"
]

let private rows width (items: string list) =
    items |> List.chunkBySize width |> List.map (fun row -> "  " + String.concat ", " row + ",\n") |> String.concat ""

let private isCased rune =
    match Rune.GetUnicodeCategory rune with
    | UnicodeCategory.UppercaseLetter
    | UnicodeCategory.LowercaseLetter
    | UnicodeCategory.TitlecaseLetter -> true
    | _ -> false

/// What may stand inside a word without ending it, for the small sigma at the end of one.
let private isIgnored rune =
    match Rune.GetUnicodeCategory rune with
    | UnicodeCategory.NonSpacingMark
    | UnicodeCategory.EnclosingMark
    | UnicodeCategory.Format
    | UnicodeCategory.ModifierLetter
    | UnicodeCategory.ModifierSymbol -> true
    | _ -> "'.:^`\u00a8\u00ad\u00af\u00b4\u00b7\u00b8\u2019".Contains(rune.ToString())

let private written =
    lazy
        $"""// Capital and small letters beyond ASCII, as DotElm.Core has them. NativeLetters.fs writes this file.
typedef struct {{ int32_t first, last, step, by; }} Shift;

static const Shift capitals[] = {{
{rows 3 (shifts (fun (rune: Rune) -> DotElm.Core.Strings.ToUpper rune))}}};

static const Shift smalls[] = {{
{rows 3 (shifts (fun (rune: Rune) -> DotElm.Core.Strings.ToLower rune))}}};

// Letters whose capital is several.
static const uint16_t longer[][4] = {{
{rows 4 longer}}};

static const int32_t cased[][2] = {{
{rows 4 (ranges isCased)}}};

// What a word goes on after.
static const int32_t ignored[][2] = {{
{rows 4 (ranges isIgnored)}}};
"""

[<Fact>]
let ``the letters of native programs are those of NET`` () =
    let path = Path.Combine(Libraries.root, "src/DotElm.InElm/native/letters.h")
    if Environment.GetEnvironmentVariable "DOTELM_ACCEPT" = "1" then File.WriteAllText(path, written.Value)
    Assert.True(
        (File.ReadAllText path = written.Value),
        "letters.h is not what .NET has now. Run this test with DOTELM_ACCEPT=1 to write it."
    )
