/// Tests that go through many files of this repository look only at those that are new to them. What passed is kept
/// for all copies of the repository. `scripts/forget-seen.sh` makes them look at everything again.
module DotElm.Tests.SeenBefore

open System
open System.Collections.Generic
open System.Diagnostics
open System.IO
open System.Security.Cryptography
open System.Text
open System.Text.RegularExpressions
open DotElm.Tests.Libraries

let private folder =
    lazy
        (let start = ProcessStartInfo("git", RedirectStandardOutput = true, WorkingDirectory = root)
         for argument in [ "rev-parse"; "--path-format=absolute"; "--git-common-dir" ] do
             start.ArgumentList.Add argument
         use started = Process.Start start
         let answer = started.StandardOutput.ReadToEnd().Trim()
         started.WaitForExit()
         Path.Combine(answer, "seen-by-tests"))

let private fingerprint (parts: string list) =
    let text = StringBuilder()
    // With its length, or two parts could be read as other two.
    for part in parts do
        text.Append(part.Length).Append(' ').Append part |> ignore
    text.ToString() |> Encoding.UTF8.GetBytes |> SHA256.HashData |> Convert.ToHexString

/// The text of these modules of the compiler, and of all that they import.
let compilerParts (modules: string list) =
    let sources = Path.Combine(root, "src/DotElm.InElm/src")
    let found = SortedDictionary<string, string>()
    let rec visit (name: string) =
        let path = Path.Combine(sources, name.Replace('.', '/') + ".elm")
        if not (found.ContainsKey name) && File.Exists path then
            let text = File.ReadAllText path
            found[name] <- text
            for item in Regex.Matches(text, @"^import ([\w.]+)", RegexOptions.Multiline) do
                visit item.Groups[1].Value
    modules |> List.iter visit
    found.Values |> List.ofSeq

/// Does the work for the texts that have not passed before with the same `means`: everything else that the answer
/// depends on. The work throws when a text is wrong, and then nothing is kept.
let withNew (name: string) (means: string list) (texts: 'a list) (textOf: 'a -> string) (work: 'a list -> unit) =
    let kept = Path.Combine(folder.Value, name)
    let before = if File.Exists kept then HashSet(File.ReadAllLines kept) else HashSet()
    let meansNow = fingerprint means
    let all = [ for text in texts -> fingerprint [ meansNow; textOf text ], text ]
    let fresh = all |> List.filter (fun (key, _) -> not (before.Contains key))
    work (List.map snd fresh)
    if not fresh.IsEmpty then
        Directory.CreateDirectory folder.Value |> ignore
        // Another copy of the repository may read it at any time.
        let written = $"{kept}.{Guid.NewGuid():N}"
        File.WriteAllLines(written, Seq.append (Seq.map fst fresh) before |> Seq.truncate 50000)
        File.Move(written, kept, true)
