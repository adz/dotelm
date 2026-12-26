/// What to write instead of a module name that means nothing. src/DotElm.InElm/src/Suggestions.elm says the same.
module internal DotElm.Compiler.Suggestions

open System

let private dotted (name: string list) = String.Join(".", name)

/// Whether one begins or ends with the other, as `File` and `FileSystem`. Shorter than three letters says nothing.
let private isLike (wanted: string) (part: string) =
    let wanted, part = wanted.ToLowerInvariant(), part.ToLowerInvariant()
    let one, other = if wanted.Length < part.Length then wanted, part else part, wanted
    one.Length > 2 && (other.StartsWith(one, StringComparison.Ordinal) || other.EndsWith(one, StringComparison.Ordinal))

/// The modules that someone who wrote this name may mean. The last part counts: `Files.Terminal` is like `Terminal`.
let private like (wanted: string list) (visible: string list seq) =
    visible |> Seq.filter (fun name -> name <> wanted && List.exists (isLike (List.last wanted)) name) |> List.ofSeq

let private all names = names |> List.map dotted |> String.concat ", "

/// For an import of a module that isn't there: those like it, or else every one there is.
let forModule (wanted: string list) (visible: string list seq) =
    match like wanted visible with
    | [] -> $"These can be imported: {all (List.ofSeq visible)}."
    | found -> $"Perhaps you mean {all found}."

/// For an import of a module whose package the project does not list.
let toInstall (package: string) = $"Run dotelm install {package}, which adds it to elm.json."

/// For `Name.value` where `Name` is no import.
let forQualifier (wanted: string list) (visible: string list seq) =
    if Seq.contains wanted visible then
        $"Add this line to the imports: import {dotted wanted}"
    else
        forModule wanted visible

/// More to say when a module doesn't have a name.
let elsewhere (home: string list) (visible: string list seq) =
    match like home visible with
    | [] -> ""
    | found -> $" Or look in {all found}."
