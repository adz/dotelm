/// A client of `dotelm serve` that knows only the pipe and its lines, as a program without Axial would.
module DotElm.Tests.PipeClient

open System
open System.IO
open System.IO.Pipes
open System.Text

type Client(pipe: string) =
    let connection = new NamedPipeClientStream(".", pipe, PipeDirection.InOut, PipeOptions.CurrentUserOnly)
    do connection.Connect 5000
    let input = new StreamReader(connection, UTF8Encoding false, false, 65536, leaveOpen = true)
    let output = new StreamWriter(connection, UTF8Encoding false, 65536, leaveOpen = true, NewLine = "\n")
    member _.Ask(line: string) : string =
        output.WriteLine line
        output.Flush()
        match input.ReadLine() with
        | null -> raise (IOException "The compiler closed the connection.")
        | reply -> reply
    interface IDisposable with
        member _.Dispose() =
            input.Dispose()
            connection.Dispose()
