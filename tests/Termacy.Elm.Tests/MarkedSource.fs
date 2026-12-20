/// Reads fixtures whose expected ranges are marked in the source: `«text»`, or `«1:text»` where there are several.
/// Positions are counted here, not taken from the compiler's lexer, so a mistake there cannot hide itself.
module Termacy.Elm.Tests.MarkedSource

open System
open System.Text
open Termacy.Elm.Compiler

type Marked =
    { Text: string
      Marks: Map<int, SourceRange> }

let read (marked: string) =
    let text = StringBuilder()
    let mutable line, column = 1, 1
    let mutable opened = []
    let mutable marks = Map.empty

    let here () =
        { Offset = text.Length
          Line = line
          Column = column }

    let mutable index = 0

    while index < marked.Length do
        match marked[index] with
        | '«' ->
            let digits =
                marked.Substring(index + 1)
                |> Seq.takeWhile Char.IsAsciiDigit
                |> Seq.toArray
                |> String

            let after = index + 1 + digits.Length

            if digits <> "" && after < marked.Length && marked[after] = ':' then
                opened <- (int digits, here ()) :: opened
                index <- after + 1
            else
                opened <- (1, here ()) :: opened
                index <- index + 1
        | '»' ->
            match opened with
            | [] -> failwith $"fixture closes a mark that is not open, at {index}"
            | (number, start) :: rest ->
                if Map.containsKey number marks then
                    failwith $"fixture has two marks numbered {number}"

                marks <- Map.add number { Start = start; End = here () } marks
                opened <- rest
                index <- index + 1
        | '\n' ->
            text.Append '\n' |> ignore
            line <- line + 1
            column <- 1
            index <- index + 1
        | character ->
            let rune = Rune.GetRuneAt(marked, index)
            text.Append(marked, index, rune.Utf16SequenceLength) |> ignore
            column <- column + 1
            index <- index + rune.Utf16SequenceLength
            ignore character

    if not opened.IsEmpty then
        failwith "fixture has a mark that is never closed"

    { Text = text.ToString()
      Marks = marks }

/// A fixture in the module every table fragment uses.
let inModule body =
    read ("module M exposing (..)\n" + body + "\n")
