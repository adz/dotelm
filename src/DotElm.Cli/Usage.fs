/// What the tool says about its own commands.
module DotElm.Cli.Usage

open System

/// Most of what anybody does, and where the rest is told.
let overview =
    """dotelm new DIR                    starts a project; --template control_example for one that controls equipment
dotelm install PACKAGE            lets the project in this folder use a package, such as dotelm/web
dotelm check --project .          is the program right? Types, rules and tests in one answer; --watch goes on
dotelm run --project .            builds and runs it; arguments for the program come after --
dotelm format --project .         lays the code out
dotelm docs                      what there is to use; dotelm docs Dict for one module, dotelm docs Dict.insert for all
                                 about one name, and dotelm docs --search TEXT to find one
dotelm build --project . --out FILE    makes a .NET library; with --as exe a program that runs by itself, and with
                                 --target c one without any .NET

Also: approve, bind, convert, derived, effects, inspect, language-server, mcp, messages, mutate, prepare, prove, replay,
serve, test and upgrade.
dotelm COMMAND --help tells all of one, and dotelm --version which dotelm this is.
"""

let private commands =
    """dotelm check --project DIR [--watch] [--all] [--alone] [--fix] [--library DIR]... [--assembly FILE]...
    Says whether the program is right: its types, its rules and its tests in one answer, and then which changes to it no
    rule or test would notice. With --watch it answers again whenever a file is saved. Exits with 1 when something is
    wrong. A rule that is tested but not proved is told, and stops only a release. What was proved and tested before is
    remembered in DIR/obj, and changes are tried only in what is new; with --all they are tried in the whole program.
    A checker stays in the background for ten minutes, which makes the next answer quick and looks for missing rules
    meanwhile: check again to see them. With --alone none stays, and one command does it all. With --fix it first writes
    the signatures and the needs that are missing (L001, L002).
dotelm new DIR [--template control_example]
    Starts a project in the new folder DIR: a small program that checks and runs, with a rule, a test and instructions
    for coding agents. With --template control_example it is a control program with a pretend tank.
dotelm install PACKAGE... [--project DIR]
    Names each package in the project's elm.json. A project can only import from the packages that are named there.
dotelm upgrade [--from FILE]
    Puts the newest release in the place of this dotelm, or the package in FILE, such as one that scripts/package.sh
    made. The new one is unpacked and tried first, and until then the old one stays. It needs curl and tar.
dotelm run --project DIR [--main Main.main] [--watch] [-- ARGUMENT...]
    Builds the program and runs it until it ends or is stopped, as by Ctrl+C. An unchanged program is not built again:
    it is kept in DIR/obj. With --watch it starts again from the beginning when its code changes; a version with errors
    is told, and the one before runs on.
dotelm build --project DIR --out FILE [--target dotnet] [--as dll] [--release] [--main Main.main]
    [--name NAME] [--format text|msbuild] [--library DIR]... [--assembly FILE]... [--short-paths]
    Makes a .NET assembly: a program that runs the value after --main, or without it one that .NET code calls. A library
    is a folder with elm.json, and an assembly is the .NET code of one. Debuggers find the sources by their whole paths;
    with --short-paths the same sources give the same bytes in any folder. With --release every condition and check must
    be proved first (the full check); one that is not may be released only when release-exceptions.json lists it with a
    reason.
dotelm build --project DIR --as exe [--aot] --out FILE [--release] [--main Main.main] [--library DIR]...
    [--assembly FILE]...
    Makes one file that runs by itself, where no .NET is installed: the value after --main, or Main.main. All of .NET is
    in it, some 85 MB. With --aot it is compiled to machine code first, which makes it small and quick to start, but not
    every .NET library works that way. A settings.json is read from beside it. This needs the .NET SDK, which downloads
    parts the first time, and --aot needs gcc or clang as well.
dotelm build --project DIR --target c --out FILE [--for win-x64 | --cc gcc|clang|ftlc]
             [--release] [--main Main.main] [--library DIR]...
    Makes one file that runs by itself, through C, without any .NET. On Linux it needs gcc or clang, or the compiler
    after --cc. For Windows on x64, made there or on Linux with --for win-x64, it needs Zig. The value after --main is a
    Terminal.Command. A part of the library that these programs do not have yet is an error that names it.
dotelm build --project DIR --pipe NAME [--main Main.main] [--name NAME] [--format text|json]
    Checks, builds and loads a development image in the running compiler. The last good version stays when a build
    fails.
dotelm prepare [--for SYSTEM]
    Makes the quick compiler, which takes a minute or two and gcc or clang. `build` and `run` use it from then on. The
    installer does this. With --for it makes the one for win-x64, linux-x64 or linux-arm64, on Linux and with zig.
dotelm docs [MODULE | MODULE.name | name] [--search TEXT] [--project DIR] [--library DIR]... [--out DIR]
    What there is to use: every module, what one has, or all about one name, with its type and examples. --search finds
    names, types such as "String -> Maybe Int", and words in descriptions. In a folder with an elm.json it tells about
    the project's own modules too, even when they have mistakes. --out writes it all as Markdown pages.
dotelm derived [TYPE | MODULE.Type]... [--project DIR] [--library DIR]...
    The code that libraries write for types with a line `deriving`, as it is added to their modules.
dotelm mutate --project DIR [--count N] [--seed N] [--format text|json]
    [--library DIR]...
    Changes the code and its conditions one small step at a time and proves each changed version. Says which
    changes were caught, and which passed every condition: one is missing there. A missed change is no failure.
dotelm test --project DIR [--test ID] [--seed N] [--count N] [--format text|json] [--fix]
    Runs exposed Test.Test values under tests/ with the bundled upstream package in isolated, bounded workers.
    With --fix it first writes the signatures and the needs that are missing.
dotelm approve --project DIR [--test ID]
    Runs the tests and writes what DotElm.Snapshot recorded to tests/snapshots/. Nothing else writes those files.
dotelm prove --project DIR [--format text|json] [--library DIR]...
    [--review FILE [--since REF]] [--why NAME [--z3]] [--list]
    Checks type rules and exposed Bool properties. --why says what was known, asked and tried for the rules of one
    definition, or for one rule, and --z3 adds each question to z3 with its answer. --list has a line for each
    definition: proved, tested, open, refused or false. --review writes what changed in rules, conditions and checks
    since the git commit REF, or lists them all without --since. Exit 0: all proved; 1: refuted or unknown; 2: request
    error.
dotelm serve --project DIR --pipe NAME [--library DIR]... [--assembly FILE]...
    Keeps a compiler running for the project, until it is stopped with Ctrl+C.
dotelm check --project DIR (--pipe NAME | --fresh) [--format text|json] [--library DIR]...
    Only the types of DIR/src, with the running compiler or from nothing. Exits with 1 when the code has errors.
dotelm language-server [--project DIR] [--library DIR]...
    Serves an editor over standard input and output. Without --project it finds the elm.json around what the
    editor opens.
dotelm mcp --project DIR [--library DIR]... [--assembly FILE]...
    Serves the look, uses, run, check, prove, test, mutate and format tools as an MCP server over stdin and stdout.
dotelm inspect --project DIR [--format text|json] (look|uses|run|check|prove|test|mutate) [JSON-arguments]
    One inspect operation as a command. The JSON arguments are the same object the MCP tools take.
dotelm replay FILE --project DIR --logic Module.name
    Runs the logic over a control program's recording and says whether it decides the same.
dotelm bind LIST --library DIR [--check]
    Writes an Elm foreign module and the C# behind it for the .NET methods that the JSON file LIST names, in the library
    folder DIR. Every call is a Task Failure, a pure one a Result Failure. --check says whether the files are current.
dotelm messages GRAMMAR --out DIR [--check]
    Writes an Elm module that reads and writes the messages of a protocol, which the file GRAMMAR describes. --check
    says whether the module is current.
dotelm effects --project DIR [--main Main.main] [--library DIR]... [--assembly FILE]...
    [--format text|json]
    Lists what the program can do to the world outside, each with the .NET function and a place that uses it, and the
    services its host must give it. Without --main it covers everything the modules expose. It also lists every
    function that says pure in the modules that it has, even one that it doesn't reach, and calls it unchecked when it
    has a reason. It only informs.
dotelm format --project DIR [--check] [FILE or DIR ...]
    Formats src/, checks/ and tests/, or the given files and folders.
dotelm format --stdin
    Formats standard input to standard output.
dotelm convert (--to-comments | --from-comments) (--project DIR | FILE ... | --stdin)
    Converts proof conditions to standard Elm comments, or restores checked syntax.
"""

let private aboutLibraries =
    """
Every command also uses the libraries that DIR/dotelm.json names, as in { "libraries": [ "../plant" ] }, and
builds the .NET code of each when it has changed. So --library and --assembly are only for others.
"""

/// Each way to give a command, without the word `dotelm`, after the name of the command.
let private said =
    ("\n" + commands).Split("\ndotelm ", StringSplitOptions.RemoveEmptyEntries)
    |> Array.map (fun part -> part.Split([| ' '; '\n' |])[0], part.Trim())

/// All that is said of one command, or the overview when there is no such command.
let about (command: string) =
    let found = said |> Array.filter (fst >> (=) command) |> Array.map snd
    if found.Length = 0 then
        $"There is no command {command}.\n\n{overview}"
    else
        let text = found |> Array.map (fun part -> $"dotelm {part}\n") |> String.concat ""
        if text.Contains "--library" then text + aboutLibraries else text

/// The same as a page of the documents.
let page () =
    let one name =
        let ways = said |> Array.filter (fst >> (=) name) |> Array.map (fun (_, part) -> $"dotelm {part}\n")
        String.concat "" [ $"\n## {name}\n\n```text\n"; String.concat "" ways; "```\n" ]
    String.concat "" [
        "# Commands\n\n"
        "Everything that `dotelm` can do. `dotelm COMMAND --help` says the same.\n"
        "`--timings` with any command tells at the end how long each of its steps took.\n\n"
        $"```text\n{overview}```\n"
        yield! said |> Array.map fst |> Array.distinct |> Array.sort |> Array.map one
        $"\n## Libraries\n{aboutLibraries}"
    ]
