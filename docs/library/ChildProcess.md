# ChildProcess

In the package dotelm/child-process. To use it: `dotelm install dotelm/child-process`

Other programs: start one, give it input, and collect what it says.

    commit : Task ChildProcess.Error String
    commit =
        ChildProcess.commandArgs "git" [ "rev-parse", "HEAD" ]
            |> ChildProcess.timeout 5000
            |> ChildProcess.run
            |> Task.map (.stdout >> ChildProcess.text >> String.trim)

There is never a shell in between, so an argument may hold any character and means only itself.

## Command

```elm
type Command
```

A program with its arguments and everything that is said about how to run it.

## commandArgs

```elm
commandArgs : String -> List String -> Command
```

A program and its arguments. A name alone is looked up in the folders of `PATH`, and never in the working folder. A
name with a slash is a path from the working folder of the program that calls this.

On Windows the ending of the name may be left out. A `.cmd` or `.bat` file is refused, since those cannot be given every
argument safely: name the program that it starts.

## workingDirectory

```elm
workingDirectory : String -> Command -> Command
```

The folder that the program works in. Without it that is the folder of the program that calls this.

## environment

```elm
environment : String -> String -> Command -> Command
```

Sets a variable for the program. It has all others that the caller has.

## removeEnvironment

```elm
removeEnvironment : String -> Command -> Command
```

Takes a variable away that the caller has.

## stdinFromText

```elm
stdinFromText : String -> Command -> Command
```

What the program reads, as UTF-8. Without this it finds the end at once.

## stdinFromBytes

```elm
stdinFromBytes : Bytes -> Command -> Command
```

What the program reads. It may end without reading all of it.

## captureAll

```elm
captureAll : Command -> Command
```

Keeps all of the output, as happens when nothing else is said.

## captureTail

```elm
captureTail : Int -> Command -> Command
```

Keeps the last bytes of the output, this many at most.

## captureNothing

```elm
captureNothing : Command -> Command
```

Reads the output and keeps nothing.

## captureStderrAll

```elm
captureStderrAll : Command -> Command
```

Keeps all that the program writes as errors. When nothing is said, that is the last 65,536 bytes.

## captureStderrTail

```elm
captureStderrTail : Int -> Command -> Command
```

Keeps the last bytes of the errors, this many at most.

## captureStderrNothing

```elm
captureStderrNothing : Command -> Command
```

Reads the errors and keeps nothing.

## timeout

```elm
timeout : Int -> Command -> Command
```

How many milliseconds the program may take until it ends. Then it is stopped, with all that it started. When nothing
is said there is no limit.

## overallTimeout

```elm
overallTimeout : Int -> Command -> Command
```

How many milliseconds everything may take. That is longer than the program itself when something that it started
still holds its output open.

## maxOutputBytes

```elm
maxOutputBytes : Maybe Int -> Maybe Int -> Command -> Command
```

How many bytes may come at most of the output and of the errors. One more, and the program is stopped. This is no
limit to what is kept.

## successCodes

```elm
successCodes : List Int -> Command -> Command
```

The exit codes that are no failure. When nothing is said, that is 0 alone.

## run

```elm
run : Command -> Task Error Completion
```

Runs the program until it has ended and all of its output is there.

## Completion

```elm
type alias Completion =
    { exitCode : Int
    , stdout : Capture
    , stderr : Capture
    }
```

How a program ended, and what it said. On Linux a program that a signal ended has 128 and the number of that signal.

## Capture

```elm
type alias Capture =
    { bytes : Bytes
    , truncated : Bool
    }
```

What is kept, and whether something before it was left out.

## text

```elm
text : Capture -> String
```

What was kept, as a text. What is no UTF-8 becomes `�`.

## whileRunning

```elm
whileRunning : (Error -> problem) -> Command -> Task problem value -> Task problem value
```

Does work while another program runs, such as a server that the work asks. When the work is done or has failed, the
program is stopped, with all that it started. When the program ends by itself the work goes on.

    ChildProcess.commandArgs "server" [ "--port", "8000" ]
        |> ChildProcess.stdoutToFile "server.log"
        |> (\server -> ChildProcess.whileRunning ChildProcess.describe server photographs)

The first argument makes a failure to start it into one of the work. Its input is empty, its output goes to a file or
nowhere, and limits and what to keep mean nothing here.

## stdoutToFile

```elm
stdoutToFile : String -> Command -> Command
```

With `whileRunning`: the file that gets what the program writes. What was in it goes.

## stderrToFile

```elm
stderrToFile : String -> Command -> Command
```

With `whileRunning`: the file that gets what the program writes as errors. It is another one than for the output.

## launch

```elm
launch : Command -> Task Error ()
```

Starts a program that goes on by itself, also when this one has ended. Nothing is known about it afterwards. In a
program through C its input is empty and its output goes nowhere, and on .NET it has those of this program.

## thisProgram

```elm
thisProgram : Task Error String
```

The path of the program that asks, so that it can start itself again. Under `dotelm run` that is dotelm's own.

## Error

```elm
type Error
    = StartFailed String String
    | TimedOut String Int
    | OverallTimedOut String Int
    | OutputTooLarge String Channel Int
    | ExitFailed String Completion
    | IoFailed String String
```

Why there is no result. Each case begins with the name of the program.

  - `StartFailed`: it could not be started, with the reason.
  - `TimedOut` and `OverallTimedOut`: it was stopped after this many milliseconds.
  - `OutputTooLarge`: it was stopped because it wrote more than this many bytes.
  - `ExitFailed`: it ended with a code that is no success.
  - `IoFailed`: its input or output broke, with the reason.

## Channel

```elm
type Channel
    = Stdout
    | Stderr
```

The two ways that a program writes.

## describe

```elm
describe : Error -> String
```

A failure in words. For `ExitFailed` those are the code and what the program wrote as errors.
