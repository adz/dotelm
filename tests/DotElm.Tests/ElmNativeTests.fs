/// Programs that the compiler in Elm writes as C do what they do on .NET, and the compiler itself is one of them.
[<DotElm.Tests.SideBySide>]
module DotElm.Tests.ElmNativeTests

open System
open System.Diagnostics
open System.IO
open DotElm.Core
open DotElm.Cli
open DotElm.Tests.Libraries
open Xunit

let private folder = "src/DotElm.InElm"

/// The part of Elm's own library for text that is written in Elm instead of C.
let private library = $"{folder}/src/NativeText.elm"

/// The compiler's own files, by paths from the root of the repository.
let private own =
    Directory.GetFiles(Path.Combine(root, folder, "src"), "*.elm", SearchOption.AllDirectories)
    |> Array.sort
    |> Array.map (fun path -> Path.GetRelativePath(root, path).Replace('\\', '/'))
    |> List.ofArray

/// Whether the compiler in Elm makes a program of some files, and its text in C or what is wrong.
let private answered (wanted: string) (texts: (string * string) list) =
    match
        Native.said Libraries.nowhere.Value Libraries.own Project.Part.Everything texts wanted |> DotElm.Cli.Host.run
    with
    | Ok answer -> true, answer
    | Error reason -> false, reason

let private compiled wanted files =
    match answered wanted [ for path in files -> path, File.ReadAllText(Path.Combine(root, path)) ] with
    | true, text -> text
    | false, faults -> failwith faults

let private run (program: string) (arguments: string list) =
    let info = ProcessStartInfo(program, arguments, WorkingDirectory = root)
    info.RedirectStandardOutput <- true
    info.RedirectStandardError <- true
    use started = Process.Start info
    let problems = started.StandardError.ReadToEndAsync()
    let output = started.StandardOutput.ReadToEnd()
    started.WaitForExit()
    if started.ExitCode <> 0 then failwith $"{program} ended with {started.ExitCode}: {problems.Result}"
    output

/// Builds a program with what is written by hand after it.
let private builtWith options place (text: string) (rest: string) =
    let source, program = Path.Combine(place, "main.c"), Path.Combine(place, "main")
    File.WriteAllText(source, text + rest)
    let usual = [ "-O1"; "-w"; "-I"; Path.Combine(root, folder, "native"); "-o"; program; source; "-lm"; "-pthread" ]
    run "gcc" (options @ usual) |> ignore
    program

let private built = builtWith []

let private inFolder work =
    let place = Directory.CreateTempSubdirectory "dotelm-native"
    try
        work place.FullName
    finally
        place.Delete true

let private compiler = lazy (File.ReadAllText(Path.Combine(root, folder, "native/compiler.c")))

/// Megabytes that are free where the system says this of itself.
[<Theory>]
[<InlineData("", "", "", 4000)>]
// Its own group has 2,000 MB and uses 700, of which 200 are files that it read.
[<InlineData("2000", "", "", 1500)>]
[<InlineData("2000", "", "1000", 500)>]
[<InlineData("", "1000", "", 500)>]
[<InlineData("400", "", "", 0)>]
let ``the compiler sees how much memory its container has left`` own above outer free =
    inFolder (fun place ->
        let write (path: string) (text: string) =
            let path = Path.Combine(place, "system", path)
            Directory.CreateDirectory(Path.GetDirectoryName path) |> ignore
            File.WriteAllText(path, text)
        let megabytes (count: int) = string (int64 count * 1024L * 1024L)
        write "proc/meminfo" $"MemTotal:  9000000 kB\nMemAvailable:  {4000 * 1024} kB\n"
        write "proc/self/cgroup" "0::/outer/above/own\n"
        for group, limit in [ "outer", outer; "outer/above", above; "outer/above/own", own ] do
            let limit = if limit = "" then "max" else megabytes (int limit)
            write $"sys/fs/cgroup/{group}/memory.max" (limit + "\n")
            write $"sys/fs/cgroup/{group}/memory.current" (megabytes 700 + "\n")
            write $"sys/fs/cgroup/{group}/memory.stat" $"anon 1\ninactive_file {megabytes 200}\n"
        let program =
            built
                place
                "#include <stdint.h>\n#include <stdio.h>\n#include <string.h>\n#include <unistd.h>\n"
                ("#include \"memory.h\"\n"
                 + "int main(int count, char** given) { printf(\"%zu\", free_memory(given[1]) >> 20); return 0; }\n")
        Assert.Equal(string free, run program [ Path.Combine(place, "system") ]))

/// `siblings` has what the system tells of each processor: those that share a core with it, itself included. The second
/// thread of a core needs as much memory as the first and adds next to nothing.
[<Theory>]
[<InlineData("0,2 1,3 0,2 1,3", "0 1 2 3", 2)>]
[<InlineData("0-1 0-1 2-3 2-3", "0 1 2 3", 2)>]
[<InlineData("0-3 0-3 0-3 0-3", "0 1 2 3", 1)>]
[<InlineData("0,2 1,3 0,2 1,3", "0 2", 1)>]
[<InlineData("0,2 1,3 0,2 1,3", "2 3", 2)>]
[<InlineData("0,2-3 1 0,2-3 0,2-3", "1 2 3", 2)>]
[<InlineData("0 1 2 3", "0 1 2 3", 4)>]
[<InlineData("", "0 1 2 3", 4)>]
let ``a program in C takes one thread for each core that it may use``
    (siblings: string)
    (allowed: string)
    (cores: int)
    =
    inFolder (fun place ->
        let words (text: string) = text.Split(' ', StringSplitOptions.RemoveEmptyEntries) |> List.ofArray
        for number, told in List.indexed (words siblings) do
            let folder = Path.Combine(place, "system", $"sys/devices/system/cpu/cpu{number}/topology")
            Directory.CreateDirectory folder |> ignore
            File.WriteAllText(Path.Combine(folder, "thread_siblings_list"), told + "\n")
        let program =
            built
                place
                "#define _GNU_SOURCE\n#include <sched.h>\n#include <stdio.h>\n#include <stdlib.h>\n"
                ("#include \"cores.h\"\n"
                 + "int main(int count, char** given) {\n"
                 + "  cpu_set_t allowed;\n  CPU_ZERO(&allowed);\n"
                 + "  for (int i = 2; i < count; i++) CPU_SET(atoi(given[i]), &allowed);\n"
                 + "  printf(\"%d\", cores_in(given[1], &allowed));\n  return 0;\n}\n")
        Assert.Equal(string cores, run program (Path.Combine(place, "system") :: words allowed)))

/// A .NET program with much memory starts the compiler, and that memory is not the compiler's.
[<Fact>]
let ``the memory of whoever starts the compiler does not count`` () =
    let code =
        """
#include <stdint.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include <sys/resource.h>
#include <sys/wait.h>
#include <unistd.h>
#include "memory.h"
int main(int count, char** given) {
  if (count == 1) {
    size_t size = 300 << 20;
    memset(malloc(size), 1, size);
    if (used_memory() < size) return 1;
    int child = vfork();
    if (!child) { execl(given[0], given[0], "child", NULL); _exit(2); }
    int how;
    waitpid(child, &how, 0);
    return how != 0;
  }
  return used_memory() > (100 << 20);
}
"""
    inFolder (fun place -> run (built place code "") [] |> ignore)

[<Fact>]
let ``a program in C says what it says on NET`` () =
    let text =
        compiled "Sampled.said" [ "tests/DotElm.Tests/fixtures/in-elm/src/Sampled.elm"; $"{folder}/src/NativeText.elm" ]
    // With the way that the compiler's own program writes a text.
    let writing = compiler.Value.Substring(0, compiler.Value.IndexOf "static int main_program")
    let main = "int main(void) { start(); write_text(MAIN(7), stdout); return 0; }\n"
    inFolder (fun place ->
        let program = built place text ("\n" + writing + main)
        Assert.Equal(InElm.call "Sampled" "said" [ box 7L ] :?> string, run program []))

[<Fact>]
let ``every character and every text of one changes case in C as in JavaScript`` () =
    let source =
        """module Sample exposing (change)

change : Int -> Int -> Int
change way code =
    case way of
        0 ->
            Char.toCode (Char.toUpper (Char.fromCode code))

        1 ->
            Char.toCode (Char.toLower (Char.fromCode code))

        2 ->
            numbered (String.toUpper (String.fromChar (Char.fromCode code)))

        _ ->
            numbered (String.toLower (String.fromChar (Char.fromCode code)))

numbered : String -> Int
numbered text =
    text |> String.foldl (\letter number -> modBy 16777213 (number * 31 + Char.toCode letter)) 7
"""
    let nativeText = File.ReadAllText(Path.Combine(root, library))
    let ok, text = answered "Sample.change" [ "Sample.elm", source; library, nativeText ]
    Assert.True(ok, text)
    let main =
        """
int main(void) {
  start();
  for (int way = 0; way < 4; way++) {
    uint32_t hash = 2166136261u;
    for (int code = 0; code <= 0x10FFFF; code++) {
      if (code >= 0xD800 && code <= 0xDFFF) continue;
      hash = (hash ^ (uint32_t)MAIN(way, code)) * 16777619u;
    }
    printf("%u\n", hash);
  }
  return 0;
}
"""
    inFolder (fun place ->
        let program = built place text main
        Assert.Equal("2368646186\n2500559573\n137831421\n673837841\n", run program []))

[<Fact>]
let ``bytes decode only complete UTF-8 characters in C`` () =
    let source =
        """module Sample exposing (said)
import Bytes.Decode as Decode
import Bytes.Encode as Encode

read count values =
    values |> List.map Encode.unsignedInt8 |> Encode.sequence |> Encode.encode |> Decode.decode (Decode.string count)

said : Int -> String
said count =
    if read count [ 0xE2, 0x82, 0xAC ] == Nothing
        && read 2 [ 0xC0, 0 ] == Nothing
        && read 2 [ 0xC2, 65 ] == Nothing
        && read 3 [ 0xED, 0xA0, 0x80 ] == Nothing
        && read 4 [ 0xF4, 0x90, 0x80, 0x80 ] == Nothing
        && read 5 [ 0, 0xF0, 0x9F, 0x98, 0x80 ] == Just "\u{0000}😀" then
        "valid UTF-8 only"
    else
        "wrong decoding"
"""
    let made, text =
        answered "Sample.said" [ "src/Sample.elm", source; library, File.ReadAllText(Path.Combine(root, library)) ]
    Assert.True(made, text)
    let writing = compiler.Value.Substring(0, compiler.Value.IndexOf "static int main_program")
    let main = "int main(void) { start(); write_text(MAIN(2), stdout); return 0; }\n"
    inFolder (fun place -> Assert.Equal("valid UTF-8 only", run (built place text ("\n" + writing + main)) []))

/// The samples that change records and trees and then look at the old ones. These answers were written down before
/// anything was changed in place, so a wrong change shows even if .NET and C make the same one.
[<Fact>]
let ``what something still has is not changed`` () =
    let expected = [
        "22,2,15,5"
        "13,7,13,4"
        "17,7,17,5"
        "7,7,7,1"
        "7,1,0,0"
        "1101,717,0,0"
        "10,987,0,0"
        "53,21,3,2"
        "8,14,7,1"
        "8,708,0,0"
        "77,97,0,0"
        "7012,1,0,0"
        "90,90014,0,0"
        "90,90031,0,0"
        "10,10014,3,2"
        "10090807,0,0,0"
        // Trees and dictionaries.
        "0,1,2,3,7,14,1004,5,6,7,8,9,10,11,12,13,14,15,16"
        "1,4,5,1007,8,11,12,14,15"
        "1,1004,5,7,14,1007,8,11,12,14,15"
        "4,1001,4,5,7,11,14,1007,8,11,12,14,15"
        "1,7,1004,7,8,14,1011,14,1,4,7,8,11,14"
        "1,4,5,7,8,11,12,1,1004,5,1007,8,1011,12,1014,15"
        "1,2,4,5,7,8,9,11,12,1014,1015,16,1,4,5,7,8,11,12,14,15"
        "4,5,7,10,14,15,20,4,7,10,14,15,20,4,7,14,15,20,4,7,14,20,4,7,14"
        "4,7,11,14,1001,2,4,5,7,8,9,11,12,14,15,16,2,8,14,22,28"
        "1,2,4,5,1007,8,11,12,14,15,1,4,5,1007,8,11,12,14,15"
        "1,7,14,1004,6,7,1014,15,1,4,5,7,8,11"
        "1,4,5,7,8,11,12,14,15,14,15,5,7,8,11,12,1,4"
        "13,14,1,4,5,7,8,11,12,14,15"
        "4,7,11,14,1001,4,8,15,1005,12,1007,8,11,12,14,15,507"
        "3,4,7,8,11,12,14"
        "1,3,4,7,11,14,1008,12"
        "1,4,5,1007,8,11,12,14,15"
        "0,2,3,5,6,7,9,10,0,5,2,7,4,1,6,3"
        "0,2,3,5,6,7,9,10,12,15,18,21,0,5,-1,7,-2,1,-3,3,-4,-5,-6,-7"
        "2,5,7,9,10,12,15,18,21,5,7,1,-3,3,-4,-5,-6,-7"
        "7,20,7,20,7,20,99,20,7,99,7,99"
        "0,1,2,3,4,5,6,7,50"
    ]
    let lines = (InElm.call "Sampled" "said" [ box 7L ] :?> string).Split '\n' |> List.ofArray
    Assert.Equal<string list>(expected, lines |> List.skip (lines.Length - expected.Length))

/// The text that a value has in C.
let private saidInC wanted texts =
    match answered wanted (texts @ [ library, File.ReadAllText(Path.Combine(root, library)) ]) with
    | false, faults -> failwith faults
    | true, made ->
        let writing = compiler.Value.Substring(0, compiler.Value.IndexOf "static int main_program")
        let main = "int main(void) { start(); write_text(MAIN(), stdout); return 0; }\n"
        inFolder (fun place -> run (built place made ("\n" + writing + main)) [])

/// The answers that are written down for .NET, and values of the other types.
[<Fact>]
let ``known answers are the same in C`` () =
    let others = [
        "()", "()"
        "{}", "{}"
        "{ b = 1, a = Just { c = 'x' } }", "{ a = Just { c = 'x' }, b = 1 }"
        "[ Just (Just -1), Nothing ]", "[Just (Just -1),Nothing]"
        "[ LT, EQ, GT ]", "[LT,EQ,GT]"
        "( Ok (), Just ( 1, \"q\\n\" ) )", "(Ok (),Just (1,\"q\\n\"))"
        "Err (Set.fromList [ ( 1, ' ' ) ])", "Err (Set.fromList [(1,' ')])"
        "Array.fromList [ Dict.empty, Dict.singleton 1.5 True ]",
        "Array.fromList [Dict.fromList [],Dict.fromList [(1.5,True)]]"
        "( \\x -> x, Debug.log \"shown\" 1 )", "(<function>,1)"
        "( List.foldl (||) False [ False, True ], List.foldl (&&) True [ False, True ] )", "(True,False)"
        "List.map2 (\\f x -> f x True) [ (||), (&&) ] [ False, False ]", "[True,False]"
    ]
    let cases = List.collect snd PrimitiveTests.known @ others
    let imports = PrimitiveTests.known |> List.map fst |> String.concat "\n"
    let imports = (imports + "\nimport Set").Split '\n' |> Array.distinct |> String.concat "\n"
    let body = String.Join("\n    , ", [ for expression, _ in cases -> $"Debug.toString ({expression})" ])
    let text =
        $"module Known exposing (all)\n{imports}\nbig = 9223372036854775807\nsmall = -9223372036854775808\n"
        + $"nan = 0 / 0\nall =\n    String.join \"\\n\" [ {body}\n    ]\n"
    let found = (saidInC "Known.all" [ "src/Known.elm", text ]).Split '\n' |> List.ofArray
    let wrong = [
        for (expression, expected), found in List.zip cases found do
            if expected <> found then $"{expression}: expected {expected}; found {found}"
    ]
    Assert.Equal("", String.Join("\n", wrong))

/// `body` is what `said` does with its number.
let private strictProgram body =
    """module Strict exposing (said)

said : Int -> String
said number =
    """
    + body
    + """

saved : { label : String }
saved =
    { label = "unused" }

field record =
    record.label

ignoring : Int -> Int -> String
ignoring _ number =
    if number > 1000 then
        ignoring number (number - 1)
    else
        "returned"

inLoop : Int -> Int -> String
inLoop number unused =
    if number <= 0 then
        "returned"
    else if number == 1 then
        inLoop 0 (modBy 0 number)
    else
        inLoop (number - 1) unused

endless : Int -> Int
endless number =
    endless (number + 1) + 1
"""

/// What `said 4` of that program ends with and writes as a C program.
let private strictInC source =
    let text =
        match
            answered "Strict.said" [ "src/Strict.elm", source; library, File.ReadAllText(Path.Combine(root, library)) ]
        with
        | true, made -> made
        | false, faults -> failwith faults
    let writing = compiler.Value.Substring(0, compiler.Value.IndexOf "static int main_program")
    let main =
        "int run(int n, char** given) { start(); write_text(MAIN(4), stdout); return 0; }\n"
        + "int main(int n, char** given) { return deeply(run, n, given); }\n"
    inFolder (fun place ->
        let info = ProcessStartInfo(built place text ("\n" + writing + main))
        info.RedirectStandardOutput <- true
        info.RedirectStandardError <- true
        use started = Process.Start info
        let errors = started.StandardError.ReadToEndAsync()
        let output = started.StandardOutput.ReadToEnd()
        started.WaitForExit()
        started.ExitCode, output + errors.Result)

[<Theory>]
[<InlineData("let\n        _ = Debug.todo \"first\"\n    in\n    \"returned\"", "Debug.todo: first")>]
[<InlineData("let\n        _ = modBy 0 number\n    in\n    \"returned\"", "modBy 0 4")>]
[<InlineData("let\n        named = modBy 0 number\n        _ = Debug.todo \"second\"\n    in\n    \"returned\"",
             "modBy 0 4")>]
[<InlineData("let\n        ( left, right ) = ( modBy 0 number, Debug.todo \"second\" )\n    in\n    \"returned\"",
             "modBy 0 4")>]
[<InlineData("case modBy 0 number of\n        _ -> \"returned\"", "modBy 0 4")>]
[<InlineData("let\n        problem = if number > 0 then Debug.todo \"first\" else []\n"
             + "        read other = other :: problem\n    in\n    \"returned\"",
             "Debug.todo: first")>]
[<InlineData("ignoring (modBy 0 number) number", "modBy 0 4")>]
[<InlineData("inLoop number (endless number)", "F007:")>]
[<InlineData("inLoop number 0", "modBy 0 1")>]
[<InlineData("let\n        _ = field saved\n    in\n    \"returned\"", "")>]
let ``finished programs work out unused values in order`` body (fault: string) =
    let source = strictProgram body
    let nativeCode, native = strictInC source
    let image = Generated.image [ Libraries.source "Strict" source ]
    let said = (Reflection.Assembly.Load image).GetType("Strict").GetMethod "said"
    let managed =
        try
            said.Invoke(null, [| 4L |]) :?> string
        with :? Reflection.TargetInvocationException as error when (error.InnerException :? DotElm.ElmFault) ->
            error.InnerException.Message
    if fault = "" then
        Assert.Equal(("returned", 0, "returned"), (managed, nativeCode, native))
    else
        Assert.True(
            (managed.Contains fault && nativeCode = 3 && native.Contains fault),
            $".NET: {managed}\nC ({nativeCode}): {native}"
        )

let private faulty =
    """module Faulty exposing (all)


all : Int -> String
all which =
    case which of
        1 ->
            shown (9223372036854775800 + which * 8)

        2 ->
            shown (-9223372036854775807 - which)

        3 ->
            shown
                (which
                    * 9223372036854775807
                )

        4 ->
            shown ((-9223372036854775804 - which) // (which - 5))

        5 ->
            shown (modBy (which - 5) 17)

        6 ->
            shown (remainderBy (which - 6) which)

        7 ->
            shown (which ^ (5 - which))

        8 ->
            shown (which ^ 64)

        9 ->
            shown (round (toFloat which / 0))

        10 ->
            shown (floor (toFloat which * -1.0e30))

        11 ->
            shown (ceiling (toFloat which * 1.5e300))

        12 ->
            shown (truncate (sqrt (toFloat -which)))

        13 ->
            Debug.todo ("write \"" ++ shown which ++ "\", 100%")

        14 ->
            shown (helper which)

        15 ->
            shown (List.sum [ 9223372036854775807, which ])

        16 ->
            shown (negate (-9223372036854775792 - which))

        18 ->
            shown (total which)

        19 ->
            shown (isEven which)

        _ ->
            "nothing"


shown : Int -> String
shown =
    String.fromInt


total : Int -> Int
total n =
    if n == 0 then
        0

    else
        n + total (n + 1)


isEven : Int -> Int
isEven n =
    if n == 0 then
        0

    else
        1 + List.sum (List.map isOdd [ n + 1 ])


isOdd : Int -> Int
isOdd n =
    2 + isEven (n + 1)


helper : Int -> Int
helper n =
    if n < 0 then
        n

    else
        helper (n * 1000)
"""

/// The same words, and the same place, as on .NET. That also says from where the function was called.
[<Fact>]
let ``a native program that stops says where and why`` () =
    let image = Generated.image [ Libraries.source "Faulty" faulty ]
    let all = (Reflection.Assembly.Load image).GetType("Faulty").GetMethod "all"
    let onDotNet (which: int) =
        try
            all.Invoke(null, [| int64 which |]) :?> string
        with :? Reflection.TargetInvocationException as error ->
            let said = error.InnerException.Message
            match said.IndexOf ", from " with
            | -1 -> said
            | place -> said.Substring(0, place) + ")"
    let library = $"{folder}/src/NativeText.elm"
    let ours = File.ReadAllText(Path.Combine(root, library))
    match answered "Faulty.all" [ "src/Faulty.elm", faulty; library, ours ] with
    | false, faults -> failwith faults
    | true, made ->
        let writing = compiler.Value.Substring(0, compiler.Value.IndexOf "static int main_program")
        let main =
            "int run(int n, char** given) { start(); write_text(MAIN(atoi(given[1])), stdout); return 0; }\n"
            + "int main(int n, char** given) { return deeply(run, n, given); }\n"
        inFolder (fun place ->
            let program = built place made ("\n" + writing + main)
            let inC (which: int) =
                let info = ProcessStartInfo(program, [ string which ])
                info.RedirectStandardOutput <- true
                info.RedirectStandardError <- true
                use started = Process.Start info
                let problems = started.StandardError.ReadToEndAsync()
                let output = started.StandardOutput.ReadToEnd()
                started.WaitForExit()
                let ended = if started.ExitCode = 0 then "" else problems.Result.TrimEnd '\n'
                Assert.True((started.ExitCode = 0 || started.ExitCode = 3), $"{which}: {started.ExitCode}")
                output + ended
            let expected = String.concat "\n" (List.map onDotNet [ 1..18 ])
            Assert.Equal(expected, String.concat "\n" (List.map inC [ 1..18 ]))
            Assert.StartsWith("src/Faulty.elm:8:19: F001: expected an Int between ", expected)
            // Which of the two is told depends on where the stack ended.
            Assert.Matches("^src/Faulty.elm:.*F007: expected calls that end; .*in Faulty.is(Even|Odd)", inC 19))

/// Without a limit it can take all memory of the computer, which then stops other programs.
[<Fact>]
let ``the compiler ends itself when it needs too much memory`` () =
    let writing = compiler.Value.Substring(0, compiler.Value.IndexOf "static int main_program")
    // Takes and uses 1 MB again and again, up to 4 GB, so that it ends without a limit too.
    let main =
        "int main(void) { set_limits(); for (int i = 0; i < 4096; i++) { memset(malloc(1 << 20), 1, 1 << 20); "
        + "usleep(200); } return 0; }\n"
    let text =
        compiled "Spread.made" [ "tests/DotElm.Tests/fixtures/in-elm/src/Spread.elm"; $"{folder}/src/NativeText.elm" ]
    inFolder (fun place ->
        let problem options megabytes =
            let info = ProcessStartInfo(builtWith options place text ("\n" + writing + main))
            info.RedirectStandardError <- true
            info.Environment["DOTELM_MEMORY"] <- megabytes
            use started = Process.Start info
            let problem = started.StandardError.ReadToEnd()
            started.WaitForExit()
            Assert.Equal(3, started.ExitCode)
            problem
        Assert.StartsWith(
            "The compiler was stopped, because it needed more than 190 MB of memory. That is three quarters of",
            problem [ "-DMOST_MEMORY=200000000" ] ""
        )
        Assert.StartsWith(
            "The compiler was stopped, because it needed more than 150 MB of memory. DOTELM_MEMORY allows no more.",
            problem [] "150"
        ))

/// How many cores this computer has. It is counted in another way than the program in C does: processors that share a
/// core tell the same about it.
let private allCores =
    lazy
        ([ 0 .. Environment.ProcessorCount - 1 ]
         |> List.map (fun number ->
             File.ReadAllText $"/sys/devices/system/cpu/cpu{number}/topology/thread_siblings_list")
         |> List.distinct
         |> List.length)

/// What a function of `Spread.elm` gives, writes to the error output, and ends with, on these processors and with this
/// for DOTELM_THREADS.
let private onEach name (places: (string * string) list) =
    let text =
        compiled $"Spread.{name}" [
            "tests/DotElm.Tests/fixtures/in-elm/src/Spread.elm"
            $"{folder}/src/NativeText.elm"
        ]
    let writing = compiler.Value.Substring(0, compiler.Value.IndexOf "static int main_program")
    // Threads are used from the first item on, and the program says whether there were any.
    let main =
        "int main(void) { set_limits(); start(); write_text(MAIN(0), stdout); "
        + "printf(\"\\n%d\", threads); return 0; }\n"
    inFolder (fun place ->
        let program = builtWith [ "-DMUCH=64" ] place text ("\n" + writing + main)
        [
            for cores, threads in places do
                let info = ProcessStartInfo("taskset", [ "-c"; cores; program ])
                info.Environment["DOTELM_THREADS"] <- threads
                info.RedirectStandardOutput <- true
                info.RedirectStandardError <- true
                use started = Process.Start info
                let problems = started.StandardError.ReadToEndAsync()
                let output = started.StandardOutput.ReadToEnd()
                started.WaitForExit()
                output.Split '\n' |> List.ofArray, problems.Result, started.ExitCode
        ])

let private everywhere = $"0-{Environment.ProcessorCount - 1}"

/// The same on one core and then on all.
let private onCores name = onEach name [ "0", ""; everywhere, "" ]

[<Fact>]
let ``a list is done by several cores without anyone seeing it`` () =
    match onCores "made" with
    | [ one, "", 0; all, "", 0 ] ->
        Assert.Equal<string list>(List.take (one.Length - 1) one, List.take (all.Length - 1) all)
        Assert.Equal("1", List.last one)
        Assert.Equal(string allCores.Value, List.last all)
        // The first item: its sum, its word, and the last three numbers of each remainder by 7.
        Assert.StartsWith("500,1000,1500,2000,2500,3000,4501500,2996,2989,2982,", one.Head)
    | other -> failwith $"{other}"

[<Fact>]
let ``the compiler has as many threads as DOTELM_THREADS asks for`` () =
    let threads = [ for output, _, _ in onEach "made" [ "0", "3"; everywhere, "2" ] -> List.last output ]
    Assert.Equal<string list>([ "3"; "2" ], threads)

[<Fact>]
let ``the first item that fails is the one that is told, on any number of cores`` () =
    for output, problems, ended in onCores "failing" do
        Assert.Equal(3, ended)
        Assert.EndsWith("found Debug.todo: 60. Write this part. (in Spread.failing)\n", problems)
        Assert.Equal<string list>([ "" ], output)

[<Fact>]
let ``what is logged keeps its order on any number of cores`` () =
    let expected = String.concat "" [ for item in 0..200 -> $"before: {item}\nafter: {item}\n" ]
    for _, problems, ended in onCores "logging" do
        Assert.Equal(expected, problems)
        Assert.Equal(0, ended)

[<Fact>]
let ``the compiler in C makes the same compiler`` () =
    let text = compiled Native.wanted own
    let program = Libraries.quickCompiler.Value
    let libraryNames =
        Catalogs.read root [ "library-signatures" ]
        |> DotElm.Cli.Host.run
        |> Result.defaultWith (string >> failwith)
        |> Map.toList
        |> List.map fst
    let again = run program (Native.wanted :: libraryNames @ "--" :: own)
    if text <> again then
        let place = Seq.zip text again |> Seq.tryFindIndex (fun (a, b) -> a <> b) |> Option.defaultValue 0
        let near (text: string) = text.Substring(max 0 (place - 60), min 160 (text.Length - max 0 (place - 60)))
        failwith $"at {place} of {text.Length} and {again.Length}:\n{near text}\n---\n{near again}"

[<Theory>]
[<InlineData("main = 1 + \"a\"", "T001")>]
[<InlineData("import Process\nimport Task\nmain = Process.spawn (Task.succeed ())",
             "C has nothing for Elm.Kernel.Scheduler.spawn")>]
[<InlineData("other = 1", "the program has no M.main")>]
let ``a program that cannot be made gives what is wrong`` (text: string) (expected: string) =
    let source = [ $"{folder}/src/NativeText.elm", File.ReadAllText(Path.Combine(root, folder, "src/NativeText.elm")) ]
    let isMade, said = answered "M.main" (("src/M.elm", $"module M exposing (..)\n{text}\n") :: source)
    Assert.False isMade
    Assert.Contains(expected, said)

let private program name =
    let text name = File.ReadAllText(Path.Combine(root, $"tests/DotElm.Tests/fixtures/native/src/{name}.elm"))
    let files = [ for file in [ name; "Binary" ] -> $"src/{file}.elm", text file ]
    match answered $"{name}.main" (files @ [ library, File.ReadAllText(Path.Combine(root, library)) ]) with
    | true, made -> made
    | false, faults -> failwith faults

/// A program that uses the tasks with files and the terminal, and holds a value of every kind while it waits.
let private withTasks = lazy (program "Main")

let private asProgram = lazy (File.ReadAllText(Path.Combine(root, folder, "native/program.c")))

/// Its exit code, all bytes that it writes, and the files it leaves in a new folder that it is given.
let private left place (start: string -> ProcessStartInfo) (input: byte array) =
    let folder = Path.Combine(place, Guid.NewGuid().ToString "N")
    Directory.CreateDirectory folder |> ignore
    let info = start folder
    info.RedirectStandardInput <- true
    info.RedirectStandardOutput <- true
    info.RedirectStandardError <- true
    use started = Process.Start info
    let all (stream: Stream) =
        use into = new MemoryStream()
        stream.CopyTo into
        Convert.ToHexString(into.ToArray())
    let problems = Threading.Tasks.Task.Run(fun () -> all started.StandardError.BaseStream)
    started.StandardInput.BaseStream.Write input
    started.StandardInput.Close()
    let output = all started.StandardOutput.BaseStream
    started.WaitForExit()
    let files =
        Directory.GetFiles(folder, "*", SearchOption.AllDirectories)
        |> Array.sort
        |> Array.map (fun path -> Path.GetRelativePath(folder, path), Convert.ToHexString(File.ReadAllBytes path))
        |> List.ofArray
    started.ExitCode, output, problems.Result, files

let private utf8 (text: string) = Text.Encoding.UTF8.GetBytes text

let private inputs = [
    utf8 (
        String.concat "\n" [
            "bytes"
            "append a one"
            "append a zwei ü 😀"
            "lines a"
            "read a"
            "read b\r"
            "write d/e/f x;y;;z"
            "lines d/e/f"
            "read d/e/f"
            "broken a"
            "half a"
        ]
    )
    utf8 (
        String.concat "\n" [
            "append a one"
            "append d/x two"
            "append d no"
            "names ."
            "names d"
            "names nothing"
            "write d/nested/marker present"
            "write d/nested/deeper/leaf present"
            "find d/nested/deeper marker d/nested"
            "find d/nested/deeper nested d"
            "find d/nested/not/there/yet marker d/nested"
            "above / no-such-name-here"
            "above . a/b"
            "above . .."
            "where /"
            "where /usr/../usr//share/."
            "exists d"
            "exists d/nested/marker"
            "exists d/none"
            "read d"
            "read d/none"
            "read none/at/all"
            "read d/nested/marker/below"
            "lines d"
            "write d no"
            "write d/nested/marker/below no"
            "delete d"
            "lock"
            "lock-failure"
            "lock"
            "clock"
            "append .hidden x"
            "append Zed x"
            "names ."
        ]
    )
    utf8 (
        String.concat "\n" [
            "append a one"
            "write b two"
            "together a b"
            "together a none"
            "delete a"
            "delete a"
            "read a"
            "lines a"
            "delete b"
            "count 3000"
        ]
    )
    utf8 (
        String.concat "\n" [
            "save a 1000"
            "save large 200000"
            "save none 0"
            "length a"
            "length large"
            "length none"
            "age a"
            "copy a b"
            "copy large b"
            "copy none c"
            "length b"
            "save a 3"
            "folder d/e/f"
            "folder d/e/f"
            "folder d"
            "folder a"
            "folder a/below"
            "save d no"
            "save d/x 5"
            "save no/x 5"
            "save a/x 5"
            "length d"
            "length no"
            "length no/x"
            "length a/x"
            "age d"
            "age no"
            "age no/x"
            "copy d x"
            "copy no x"
            "copy no/x x"
            "move a b"
            "move a d/a"
            "move a d/b"
            "replace d/a b"
            "length b"
            "replace b b"
            "replace d/x no/x"
            "replace d/x a/x"
            "replace d/x d/e"
            "replace d/e z"
            "replace no z"
            "names ."
            "names d"
        ]
    )
    utf8 "stop 7\nnever"
    utf8 "ab\nfail with ü"
    utf8 "ab\nrest\none\r\ntwo\n\nthree"
    utf8 ""
    utf8 "\uFEFFfirst line has a mark\rsecond\r\n\n\nlast"
    [|
        yield! utf8 "abc"
        0xFFuy
        0xC3uy
        yield! utf8 " \n"
        0xF0uy
        0x9Fuy
        0x98uy
        yield! utf8 "x\n"
        0xEDuy
        0xA0uy
        0x80uy
    |]
]

/// In C it gives memory back after every step and spoils what it leaves, so that anything it forgets to keep shows.
[<Fact>]
let ``a program in C does the work that it does on NET`` () =
    inFolder (fun place ->
        let program = builtWith [ "-DFEW=1"; "-DSPOIL" ] place withTasks.Value ("\n" + asProgram.Value)
        let inZone (info: ProcessStartInfo) =
            info.Environment["TZ"] <- "Asia/Kolkata"
            info
        let native folder = ProcessStartInfo(program, [ folder; "one"; "zwei ü" ]) |> inZone
        let project = Path.Combine(root, "tests/DotElm.Tests/fixtures/native")
        let onNet folder =
            let tool = Path.Combine(AppContext.BaseDirectory, "dotelm.dll")
            ProcessStartInfo(
                Environment.ProcessPath,
                [ tool; "run"; "--project"; project; "--"; folder; "one"; "zwei ü" ]
            )
            |> inZone
        let shown (hexadecimal: string) = Text.Encoding.UTF8.GetString(Convert.FromHexString hexadecimal)
        for input in inputs do
            let expected = left place onNet input
            let actual = left place native input
            let describe (code, output, problems, files) =
                $"exit {code}:\n{shown output}\n{shown problems}\nFiles: {files}"
            Assert.True(
                (expected = actual),
                $"Input: {Text.Encoding.UTF8.GetString input}\n.NET {describe expected}\nC {describe actual}"
            )
        let _, output, _, _ = left place native (utf8 "clock")
        Assert.Contains("5 waited", Text.Encoding.UTF8.GetString(Convert.FromHexString output))
        Assert.Equal(
            (1, "", Convert.ToHexString(utf8 "no folder ü\n"), []),
            left place (fun _ -> ProcessStartInfo program) (utf8 "")
        ))

[<Fact>]
let ``NET and C use the same lock and a killed holder releases it`` () =
    inFolder (fun folder ->
        let program = builtWith [ "-DFEW=1"; "-DSPOIL" ] folder withTasks.Value ("\n" + asProgram.Value)
        let tool = Path.Combine(AppContext.BaseDirectory, "dotelm.dll")
        let project = Path.Combine(root, "tests/DotElm.Tests/fixtures/native")
        let net () = ProcessStartInfo(Environment.ProcessPath, [ tool; "run"; "--project"; project; "--"; folder ])
        let native () = ProcessStartInfo(program, [ folder ])
        let start (info: ProcessStartInfo) =
            info.RedirectStandardInput <- true
            info.RedirectStandardOutput <- true
            info.RedirectStandardError <- true
            Process.Start info
        let line (child: Diagnostics.Process) =
            child.StandardOutput.ReadLineAsync().WaitAsync(TimeSpan.FromSeconds 20.).GetAwaiter().GetResult()
        let attempt contender =
            use child = start (contender ())
            child.StandardInput.WriteLine "lock"
            child.StandardInput.Close()
            Assert.Equal("", line child)
            let answer = line child
            Assert.True(child.WaitForExit 20000)
            answer
        for holder, contender in [ net, native; native, net ] do
            use child = start (holder ())
            try
                child.StandardInput.WriteLine "hold"
                child.StandardInput.Flush()
                Assert.Equal("", line child)
                Assert.Equal("holding", line child)
                Assert.Equal("failed Busy", attempt contender)
            finally
                if not child.HasExited then child.Kill()
                Assert.True(child.WaitForExit 20000)
            Assert.Equal("acquired", attempt contender))

[<Fact>]
let ``what a new C compiler refuses goes to the next, and the mistakes of gcc are told`` () =
    inFolder (fun place ->
        let write name (text: string) =
            let path = Path.Combine(place, name)
            File.WriteAllText(path, text)
            path
        let refuses = write "refuses" "#!/bin/sh\necho 'no such type' >&2\nexit 1\n"
        File.SetUnixFileMode(refuses, UnixFileMode.UserRead ||| UnixFileMode.UserExecute)
        let made = Path.Combine(place, "made")
        let make text compilers =
            Native.runFirst Native.noZig compilers [ "-o"; made; write "main.c" text ] |> DotElm.Cli.Host.run
        let refusing: Native.CCompiler = { Command = refuses; Options = []; IsNew = true }
        let gcc: Native.CCompiler = { Command = "gcc"; Options = []; IsNew = false }
        Assert.Equal(Ok(), make "int main(void) { return 0; }" [ refusing; gcc ])
        Assert.Equal("", run made [])
        match make "int main(void) { return 0; }" [ { refusing with IsNew = false }; gcc ] with
        | Error reason -> Assert.Contains("no such type", reason)
        | Ok() -> failwith "It went on after a mistake."
        match make "int main(void) { return nothing; }" [ refusing; gcc ] with
        | Error reason -> Assert.Contains("nothing", reason)
        | Ok() -> failwith "It made a program with a mistake."
        let missing: Native.CCompiler = { Command = Path.Combine(place, "nowhere"); Options = []; IsNew = false }
        match make "int main(void) { return 0; }" [ missing ] with
        | Error reason ->
            Assert.StartsWith(
                "A program for another system is made with zig, which could not be started. Install it",
                reason
            )
        | Ok() -> failwith "Nothing made a program.")

[<Fact>]
let ``a system that no compiler can be made for is refused, with those that can`` () =
    match Native.preparedFor "win-arm64" |> DotElm.Cli.Host.run with
    | Error reason ->
        Assert.Equal(
            "There is no compiler for win-arm64. There can be one for: linux-arm64, linux-x64, win-x64.",
            reason
        )
    | Ok made -> failwith $"It made {made}."

/// The tool with these arguments, when programs are looked for in `path`: its exit code and all that it says.
let private dotelmIn (path: string) folder (arguments: string list) =
    let tool = Path.Combine(AppContext.BaseDirectory, "dotelm.dll")
    let info = ProcessStartInfo(Environment.ProcessPath, tool :: arguments, WorkingDirectory = folder)
    info.RedirectStandardOutput <- true
    info.RedirectStandardError <- true
    info.Environment["PATH"] <- path
    use started = Process.Start info
    let problems = started.StandardError.ReadToEndAsync()
    let output = started.StandardOutput.ReadToEnd()
    started.WaitForExit()
    started.ExitCode, output + problems.Result

/// Not every computer has zig, which makes programs for Windows.
let private hasZig () =
    (Environment.GetEnvironmentVariable "PATH").Split Path.PathSeparator
    |> Array.exists (fun folder -> File.Exists(Path.Combine(folder, "zig")))

/// A program that hands all it is given to another one, which it finds where these tests find theirs.
let private calling (program: string) =
    let path = Environment.GetEnvironmentVariable "PATH"
    $"#!/bin/sh\nPATH='{path}' exec {program} \"$@\"\n"

let private dotelm folder arguments = dotelmIn (Environment.GetEnvironmentVariable "PATH") folder arguments

/// The compiler itself is made this way too, and two commands can start doing that at the same moment.
/// Its memory moves after every step, so what the other cores make has to move along.
[<Fact>]
let ``a program that carries out tasks uses several cores without anyone seeing it`` () =
    inFolder (fun place ->
        let telling = "\n__attribute__((destructor)) static void tell(void) { fprintf(stderr, \"%d\", threads); }\n"
        let options = [ "-DMUCH=64"; "-DFEW=1"; "-DSPOIL" ]
        let program = builtWith options place (program "Rounds") ("\n" + asProgram.Value + telling)
        let on (cores: string) =
            let code, output, threads, _ =
                left place (fun _ -> ProcessStartInfo("taskset", [ "-c"; cores; program ])) [||]
            Assert.Equal(0, code)
            output, Text.Encoding.UTF8.GetString(Convert.FromHexString threads)
        let one, all = on "0", on $"0-{Environment.ProcessorCount - 1}"
        Assert.Equal(31, (Text.Encoding.UTF8.GetString(Convert.FromHexString(fst one))).Split('\n').Length)
        Assert.Equal(fst one, fst all)
        Assert.Equal(("1", string allCores.Value), (snd one, snd all)))

[<Fact>]
let ``programs made at the same time do not disturb each other, nor files with a name like theirs`` () =
    inFolder (fun folder ->
        Directory.CreateDirectory(Path.Combine(folder, "shop/src")) |> ignore
        let main =
            "import Task\nimport Terminal\n\n\n"
            + "main =\n    Terminal.command (Terminal.write \"42\" |> Task.map (\\_ -> 0))\n"
        File.WriteAllText(Path.Combine(folder, "shop/src/Main.elm"), "module Main exposing (main)\n\n" + main)
        let own = Path.Combine(folder, "app.c")
        File.WriteAllText(own, "mine")
        let build _ = dotelm folder [ "build"; "--project"; "shop"; "--target"; "c"; "--out"; "app" ]
        for code, said in Array.Parallel.map build [| 1..4 |] do
            Assert.True((code = 0), said)
        Assert.Equal("42", run (Path.Combine(folder, "app")) [])
        Assert.True(File.Exists own, "the build deleted a file of someone else")
        Assert.Equal("mine", File.ReadAllText own)
        Assert.Equal(2, Directory.GetFiles(folder).Length))

/// With a library of its own, and with what cannot be made.
[<Fact>]
let ``the build command makes a native program`` () =
    inFolder (fun folder ->
        let write path (text: string) =
            let path = Path.Combine(folder, path)
            Directory.CreateDirectory(Path.GetDirectoryName path) |> ignore
            File.WriteAllText(path, text)
        let main body =
            $"module Main exposing (main)\n\nimport Euro\nimport FlatArray\nimport Task\nimport Terminal\n\n\n{body}\n"
        let command task = main $"main =\n    Terminal.command ({task} |> Task.map (\\_ -> 0))"
        let build out = dotelm folder [ "build"; "--project"; "shop"; "--target"; "c"; "--out"; out ]
        let refused (expected: string) text =
            write "shop/src/Main.elm" text
            let code, said = build "out/refused"
            Assert.Equal(1, code)
            Assert.Contains(expected, said)
            Assert.False(File.Exists(Path.Combine(folder, "out/refused")))
        write
            "euro/elm.json"
            """{ "type": "package", "name": "shop/euro", "summary": "Money", "license": "MIT",
            "version": "1.0.0", "exposed-modules": [ "Euro" ], "elm-version": "0.19.0 <= v < 0.20.0",
            "dependencies": { "elm/core": "1.0.0 <= v < 2.0.0" }, "test-dependencies": {} }"""
        write
            "euro/src/Euro.elm"
            "module Euro exposing (shown)\n\n\nshown cents =\n    String.fromInt cents ++ \" cents\"\n"
        let code, said = dotelm folder [ "new"; "shop" ]
        Assert.True((code = 0), said)
        write "shop/dotelm.json" """{ "libraries": [ "../euro" ] }"""
        let code, said = dotelm folder [ "install"; "dotelm/flat-array"; "elm/json"; "--project"; "shop" ]
        Assert.True((code = 0), said)
        let price = "FlatArray.repeat 3 1 |> FlatArray.set 1 40 |> FlatArray.push 0 |> FlatArray.foldl (+) 0"
        write "shop/src/Main.elm" (command $"Terminal.write (Euro.shown ({price}))")
        let code, said = build "out/shop"
        Assert.True((code = 0), said)
        Assert.Equal("42 cents", run (Path.Combine(folder, "out/shop")) [])
        Assert.Equal<string array>(
            [| "shop" |],
            Directory.GetFiles(Path.Combine(folder, "out")) |> Array.map Path.GetFileName
        )
        // Without gcc, and then with a clang that is really gcc.
        let onlyIn tools out = dotelmIn tools folder [ "build"; "--project"; "shop"; "--target"; "c"; "--out"; out ]
        let tools = Directory.CreateDirectory(Path.Combine(folder, "tools")).FullName
        let code, said = onlyIn tools "out/refused"
        Assert.Equal(1, code)
        Assert.Contains("gcc or clang, and neither could be started", said)
        write "tools/clang" (calling "gcc")
        File.SetUnixFileMode(Path.Combine(tools, "clang"), UnixFileMode.UserRead ||| UnixFileMode.UserExecute)
        let code, said = onlyIn tools "out/shop"
        Assert.True((code = 0), said)
        Assert.Equal("42 cents", run (Path.Combine(folder, "out/shop")) [])
        command "Terminal.write (String.reverse 1)" |> refused "T001"
        main "main =\n    3" |> refused "Main.main is something else"
        command "Terminal.write \"\""
        |> _.Replace("import Euro", "import Process").Replace("Terminal.write \"\"", "Process.spawn (Task.succeed ())")
        |> refused "A program through C cannot use this yet: Process.spawn."
        command "Terminal.write (Json.Encode.encode 0 Json.Encode.null)"
        |> _.Replace("import Euro", "import Json.Encode")
        |> refused "A program through C cannot use this yet: elm/json.")

[<Fact>]
let ``the build command makes a program for Windows on Linux`` () =
    inFolder (fun folder ->
        let code, said = dotelm folder [ "new"; "shop" ]
        Assert.True((code = 0), said)
        File.WriteAllText(
            Path.Combine(folder, "shop/src/Main.elm"),
            "module Main exposing (main)\n\nimport Task\nimport Terminal\n\n\n"
            + "main =\n    Terminal.command (Terminal.write \"\" |> Task.map (\\_ -> 0))\n"
        )
        let cross system out =
            dotelm folder [ "build"; "--project"; "shop"; "--target"; "c"; "--for"; system; "--out"; out ]
        let code, said = cross "win-arm64" "out/refused.exe"
        Assert.Equal(2, code)
        Assert.Contains("--for win-x64", said)
        let code, said = cross "win-x64" "out/shop.exe"
        if hasZig () then
            Assert.True((code = 0), said)
            Assert.StartsWith("4D5A", Convert.ToHexString(File.ReadAllBytes(Path.Combine(folder, "out/shop.exe"))))
        else
            Assert.Equal(1, code)
            Assert.Contains("is made with zig, which could not be started. Install it", said))

/// Every one of 300,000 steps makes something new, in 1 MB.
[<Fact>]
let ``a program in C runs on in the memory it was given`` () =
    inFolder (fun place ->
        let program = builtWith [ "-DAREA=1048576" ] place withTasks.Value ("\n" + asProgram.Value)
        let code, _, problems, _ =
            left place (fun folder -> ProcessStartInfo(program, [ folder ])) (utf8 "count 300000\nstop 0")
        Assert.Equal((0, ""), (code, problems)))

/// One program starts `helper.c` in every way. The folder is another for each, as some of its cases leave a file.
[<Fact>]
let ``a program in C starts other programs as it does on NET`` () =
    inFolder (fun place ->
        let native = builtWith [ "-DFEW=1"; "-DSPOIL" ] place (program "Starts") ("\n" + asProgram.Value)
        let project = Path.Combine(root, "tests/DotElm.Tests/fixtures/native")
        let helper = Path.Combine(place, "helper")
        run "gcc" [ "-O1"; "-w"; "-o"; helper; Path.Combine(project, "helper.c") ] |> ignore
        let onNet folder =
            let tool = Path.Combine(AppContext.BaseDirectory, "dotelm.dll")
            ProcessStartInfo(
                Environment.ProcessPath,
                [ tool; "run"; "--project"; project; "--main"; "Starts.main"; "--"; helper; folder ]
            )
        let said start =
            let start folder =
                let work = Directory.CreateDirectory(Path.Combine(folder, "work")).FullName
                let info: ProcessStartInfo = start work
                info.Environment["DOTELM_KEPT"] <- "kept"
                info.Environment["DOTELM_GONE"] <- "gone"
                info
            let code, output, problems, _ = left place start [||]
            let text (hexadecimal: string) = Text.Encoding.UTF8.GetString(Convert.FromHexString hexadecimal)
            Assert.True((code = 0), text problems)
            (text output).Replace(helper, "HELPER").Split('\n', StringSplitOptions.RemoveEmptyEntries)
        let expected = File.ReadAllLines(Path.Combine(project, "starts.txt"))
        for start in [ onNet; (fun folder -> ProcessStartInfo(native, [ helper; folder ])) ] do
            Assert.Equal<string array>(expected, said start))

/// A device on this computer that does with each connection what the line that it gets says.
let private device () =
    let listener = new Net.Sockets.TcpListener(Net.IPAddress.Loopback, 0)
    listener.Start()
    let rec serve (stream: Net.Sockets.NetworkStream) = task {
        let line = ResizeArray<byte>()
        let one = Array.zeroCreate<byte> 65536
        let mutable isOpen = true
        while isOpen && not (line.Contains 10uy) do
            let! got = stream.ReadAsync(one, 0, one.Length)
            isOpen <- got > 0
            line.AddRange(one[.. got - 1])
        if isOpen then
            let text = Text.Encoding.ASCII.GetString(line.ToArray())
            let slowly (milliseconds: int) = task {
                for value in line do
                    do! stream.WriteAsync(ReadOnlyMemory [| value |])
                    do! Threading.Tasks.Task.Delay milliseconds
            }
            match text.TrimEnd '\n' with
            | "hang" -> ()
            | "half" -> do! stream.WriteAsync(ReadOnlyMemory [| 1uy; 2uy |])
            | "crawl" -> do! slowly 100
            | "bytes" -> do! slowly 1
            | "rubbish" -> do! stream.WriteAsync(ReadOnlyMemory [| 0uy; 255uy; 0uy; 10uy |])
            | "drop" ->
                do! stream.WriteAsync(ReadOnlyMemory [| 1uy; 2uy |])
                stream.Close()
            | "reset" ->
                // The stream would say goodbye first.
                stream.Socket.LingerState <- Net.Sockets.LingerOption(true, 0)
                stream.Socket.Close()
            | _ -> do! stream.WriteAsync(ReadOnlyMemory(line.ToArray()))
            if stream.CanRead then return! serve stream
    }
    let accept = task {
        while true do
            let! client = listener.AcceptTcpClientAsync()
            serve (client.GetStream()) |> ignore
    }
    ignore accept
    listener

/// The device sends every byte by itself, hangs, stops halfway, sends rubbish, closes and breaks the connection.
[<Fact>]
let ``a program in C talks over TCP as it does on NET`` () =
    inFolder (fun place ->
        let native = builtWith [ "-DFEW=1"; "-DSPOIL" ] place (program "Talk") ("\n" + asProgram.Value)
        use device = device ()
        let port = string (device.LocalEndpoint :?> Net.IPEndPoint).Port
        let project = Path.Combine(root, "tests/DotElm.Tests/fixtures/native")
        let onNet _ =
            let tool = Path.Combine(AppContext.BaseDirectory, "dotelm.dll")
            ProcessStartInfo(
                Environment.ProcessPath,
                [ tool; "run"; "--project"; project; "--main"; "Talk.main"; "--"; port ]
            )
        let expected = [
            "good: 4 bytes, sum 425"
            "bytes: 5 bytes, sum 551"
            "long: 200004 bytes, sum 24000432"
            "twice: 4 bytes, sum 425, 5 bytes, sum 551"
            "hang: failed: nothing came of it in time"
            "half: failed: nothing came of it in time"
            "crawl: failed: nothing came of it in time"
            "rubbish: failed: a zero in it"
            "drop: failed: the other side closed the connection"
            "reset: failed: the connection was lost"
            "closed here: failed: the connection was lost"
            "no byte: failed: a byte is 0 to 255, not 256"
            "port 0: failed: there is no port 0"
            "nobody: failed: nothing accepts a connection there"
            "no time: failed: nothing came of it in time"
            "good: 4 bytes, sum 425"
        ]
        let input =
            expected |> List.map (fun line -> line.Substring(0, line.IndexOf ':')) |> String.concat "\n" |> utf8
        let check start =
            let _, output, problems, _ = left place start input
            let text (hexadecimal: string) = Text.Encoding.UTF8.GetString(Convert.FromHexString hexadecimal)
            Assert.Equal(String.concat "\n" expected + "\n", text output + text problems)
        check (fun _ -> ProcessStartInfo(native, [ port ]))
        check onNet)
