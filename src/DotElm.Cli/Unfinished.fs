/// A program for checks and tests makes a value when something first asks for it, and notes that it has begun, so that
/// a value that needs itself is found. A fault leaves that note behind.
module DotElm.Cli.Unfinished

open System
open System.Reflection

/// Forgets which values of this program were begun, so that the next to ask gets the same fault again and not that
/// the value needs itself. Nothing of the program may be running.
let forgetIn (assembly: Assembly) : unit -> unit =
    let anyone = BindingFlags.NonPublic ||| BindingFlags.Public
    let states =
        lazy
            [|
                for kind in assembly.GetTypes() do
                    if not kind.ContainsGenericParameters then
                        for field in kind.GetFields(BindingFlags.Static ||| anyone) do
                            if field.Name.EndsWith(".state", StringComparison.Ordinal) then field
            |]
    fun () ->
        for state in states.Value do
            if state.GetValue null = box 1 then state.SetValue(null, 0)
