# What a project becomes

While you work, `dotelm run --project .` builds the program and runs it. For anything else there are three questions.

| Option | Question | Values |
| --- | --- | --- |
| `--target` | What is it built on? | `dotnet`, the usual one, with every library; or `c`, without any .NET |
| `--as` | What do you get? | `dll`, for .NET code to load; or `exe`, one file that runs by itself |
| `--aot` | Is a .NET program compiled to machine code beforehand? | Give it or leave it out. With `c` it always is |

| Command | You get | Needs on the other computer | Needed to build it |
| --- | --- | --- | --- |
| `dotelm build --project . --out Shop.dll` | A library for C# or F# ([dotnet.md](dotnet.md)) | .NET 8 or later, and a program that loads it | Nothing more |
| `dotelm build --project . --as exe --out shop` | A program with .NET inside, some 80 to 110 MB | Nothing | .NET SDK |
| `dotelm build --project . --as exe --aot --out shop` | A small program that starts at once | Nothing | .NET SDK, and gcc or clang |
| `dotelm build --project . --target c --out shop` | A small program without .NET | Nothing | gcc or Clang on Linux, Zig for Windows |

dotelm itself runs on .NET 10 or 11, and `dotelm --version` tells which. What it makes does not depend on that: a library
from `dotelm build` works in a program on .NET 8 or any later one. With .NET code of your own in it, it needs the version
that this code is built for, so give that `net8.0` too.

Elm called from C# or F# can also be built with that project: see `ElmProject` in [dotnet.md](dotnet.md).

`src/` and what its functions answer are the same in all of them. What differs is which libraries there are.

## What works where

| | `dotnet` | `c` |
| --- | --- | --- |
| elm/core without tasks | yes | yes |
| elm/random, as a `Generator` with a `Seed` | yes | yes |
| `Url.Builder` | yes | paths, but no queries yet |
| elm/bytes | yes | yes |
| elm/json and file, and `Url.Parser` | yes | not yet |
| `Terminal`, `FileSystem`, `Files` | yes | yes, including on Windows |
| `ChildProcess` | yes | yes, including on Windows |
| `Connection` (TCP) | yes | Linux only |
| `Time.now`, `Time.here`, `Process.sleep` | yes | yes |
| `Http`, concurrent Elm tasks | yes | not yet |
| `Control`, `Modbus`, `Settings` | yes | not yet |
| Your own libraries, Elm only | yes | yes |
| Your own libraries with .NET code | yes | no |
| `main` | a `Terminal.Command`, a `Task`, or what a library runs | a `Terminal.Command` |
| Linux | tested | tested |
| Windows | tested | x64 with Zig |
| macOS | not tested | no |

## Using a library

Name its folder in `dotelm.json`, beside `elm.json`. Every command and every target then uses it:

```json
{ "libraries": [ "../money", "../plant" ] }
```

| The library is | It has | Read |
| --- | --- | --- |
| Elm | `elm.json` and `src/` | |
| .NET code that Elm calls | also a `foreign module` and one .NET project | [boundary.md](boundary.md), [foreign.md](foreign.md) |
| A NuGet package or an assembly | the same: refer to the package in that .NET project | [boundary.md](boundary.md) |

`dotelm bind` writes the foreign module for an assembly that you have. Libraries in C cannot be linked yet.

## A program with .NET

```sh
dotelm build --project . --as exe --out shop
./shop 4200
```

| | Without `--aot` | With `--aot` |
| --- | --- | --- |
| Size of the program from `dotelm new` | 79 MB | 4 MB |
| The time it runs | 80 ms | 3 ms |
| Size of a small web server | 106 MB | 11 MB |
| .NET libraries | all work | one that makes code or looks up types while it runs may fail |

- **It runs on** the kind of system that it was built on.
- **The .NET SDK makes it,** and downloads the parts that it needs the first time. If the project's folder or one above
  it has a `global.json`, that says which SDK.
- **With `--aot`, try the parts that the SDK warns of** before you rely on them. dotelm repeats those warnings for your
  own libraries.
- **Settings** come from the environment and from a `settings.json` beside the program
  ([programs.md](programs.md#settings)).

## A program through C

```sh
dotelm build --project . --target c --out shop
./shop 4200
```

- On Linux, gcc is preferred to Clang. `--cc gcc`, `--cc clang` or `--cc ftlc` selects one explicitly. Use FTLC only if it supports your program.
- On Linux, `dotelm build --project . --target c --for win-x64 --out shop.exe` cross-builds with Zig on the PATH. On Windows x64, omit `--for` and use Zig on the PATH.
- A Linux program built with gcc or Clang needs a C library at least as new as the one it was built against.

## When a program cannot go on

A program that cannot go on says why and where, in the same words as on .NET, and ends with exit code 3. The codes are
in [codes.md](codes.md):

```text
src/Main.elm:13:5: F001: expected an Int between -9223372036854775808 and 9223372036854775807; found 4294967296 * 4294967296. Use smaller numbers, or a Float. (in Main.area)
```

With `--target c`, a program that uses what is missing there is not made:

```text
A program through C cannot use this yet: Process.spawn. `--as exe` without `--target c` can.
```

`--release` works for every `dotelm build`: nothing is made until every condition is proved or listed as an exception.
