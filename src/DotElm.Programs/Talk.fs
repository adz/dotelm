/// A program that asks before it gives its last word. Its questions are lines, with an empty line after them, and for
/// each it gets one line. What it prints after that, until it ends, is its last word.
module DotElm.Programs.Talk

open System
open System.Text
open Axial
open Axial.Process

let private lines (texts: string list) =
    let made = StringBuilder()
    for text in texts do
        made.Append(text).Append '\n' |> ignore
    made.ToString()

/// A text on one line. The compiler in Elm writes texts in this way too, and `Told.plain` reads them.
let escaped (text: string) = text.Replace("\\", "\\\\").Replace("\t", "\\t").Replace("\n", "\\n").Replace("\r", "\\r")

/// The answers in the way that the program reads them: how many there are, and then each of them on a line.
let told (answers: string list) : string = string answers.Length :: List.map escaped answers |> lines

/// When `answer` fails, the program is stopped.
let run<'env when 'env :> IHasProcess>
    program
    arguments
    (answer: string list -> Flow<'env, string, string list>)
    : Flow<'env, Tools.Problem, string> =
    flow {
        let! (input: Queue<byte array>) = Queue.unbounded ()
        let heard (before: string list) (line: string) =
            if line <> "" then
                Flow.succeed (line :: before)
            else
                answer (List.rev before)
                |> Flow.bind (fun answers -> Queue.offer (Encoding.UTF8.GetBytes(told answers)) input)
                |> Flow.map (fun _ -> [])
        let! rest, _ =
            Process.commandArgs program arguments
            |> Process.stdinFrom (InputSource.Stream(FlowStream.fromDequeue input))
            |> Process.captureStderrAll
            |> Process.maxLineLength Int32.MaxValue
            |> Process.streamStdoutLines
            |> ProcessStream.runFoldFlow heard []
            |> Flow.mapError (function
                | ProcessStreamError.ProcessFailed problem -> Tools.problem problem
                | ProcessStreamError.ConsumerFailed reason -> Tools.Problem.Interrupted reason)
        return lines (List.rev rest)
    }
