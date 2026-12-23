/// What a command prints, through the console of its host.
module DotElm.Cli.Say

let private console = Host.live.Console

/// Prints the text as it is.
let text (words: string) = console.Write words
let line (words: string) = console.WriteLine words

/// Prints among the errors, which another program does not read as the answer.
let aside (words: string) = console.WriteError words
let asideLine (words: string) = console.WriteErrorLine words
