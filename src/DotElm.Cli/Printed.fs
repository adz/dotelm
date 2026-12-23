/// What an Elm program prints while it is tested. It prints through .NET's own console, so that is what is exchanged.
module DotElm.Cli.Printed

open System
open System.IO

/// Sends everything that is printed to the writer, until the result is disposed of.
let into (writer: TextWriter) : IDisposable =
    let output, errors = Console.Out, Console.Error
    Console.SetOut writer
    Console.SetError writer
    { new IDisposable with
        member _.Dispose() =
            Console.SetOut output
            Console.SetError errors
    }
