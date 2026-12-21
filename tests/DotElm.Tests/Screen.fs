/// What a command prints, kept apart for each test, so tests that read it can run side by side.
module DotElm.Tests.Screen

open System
open System.IO
open System.Text
open System.Threading

/// Writes to what the current test captures, or to the real screen outside a capture. A thread or task started inside
/// a capture belongs to it.
type private Shared(real: TextWriter) =
    inherit TextWriter()
    let captured = AsyncLocal<TextWriter>()
    let target () = if isNull captured.Value then real else captured.Value
    member _.Capture(writer: TextWriter) = captured.Value <- writer
    override _.Encoding = Encoding.UTF8
    override _.Write(text: char) = target().Write text
    override _.Write(text: string) = target().Write text
    override _.Write(buffer: char array, index: int, count: int) = target().Write(buffer, index, count)
    override _.Flush() = target().Flush()

let private shared =
    lazy
        (let output, errors = new Shared(Console.Out), new Shared(Console.Error)
         Console.SetOut output
         Console.SetError errors
         output, errors)

/// Runs an action and gives its answer, what it printed and what it printed as errors.
let capture (action: unit -> 'answer) : 'answer * string * string =
    let output, errors = shared.Value
    use text = new StringWriter()
    use problems = new StringWriter()
    // These may be written by several threads at once. What they hold is read from the writers inside them.
    output.Capture(TextWriter.Synchronized text)
    errors.Capture(TextWriter.Synchronized problems)
    try
        let answer = action ()
        answer, text.ToString(), problems.ToString()
    finally
        output.Capture null
        errors.Capture null
