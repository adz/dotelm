# What a project becomes

The same Elm source can run in four ways. Pick one by where the program has to live.

| You want | Command | You get | Needs on the other computer |
| --- | --- | --- | --- |
| To run it here, while you work | `dotelm run --project .` | A running program | dotelm |
| A program of its own | `dotelm build --target native` ([below](#native-programs)) | One small file | Linux |
| Elm called from C# or F# | `ElmProject` in a project ([dotnet.md](dotnet.md)) | Part of that program | What it needs |
| Only the .NET assembly | `dotelm build --project . --out Shop.dll` | An assembly for .NET code to load | .NET 10 |

`src/` and what its functions answer are the same in all four. What differs is which libraries there are.

## What works where

| | .NET | Native |
| --- | --- | --- |
| elm/core without tasks | yes | yes |
| elm/random, as a `Generator` with a `Seed` | yes | yes |
| `Url.Builder` | yes | paths, but no queries yet |
| elm/json, bytes and file, and `Url.Parser` | yes | not yet |
| `Terminal`, `FileSystem`, `Connection` (TCP) | yes | yes |
| Waiting, the time of day, `Http` | yes | not yet |
| `Control`, `Modbus`, `Settings` | yes | not yet |
| Your own libraries, Elm only | yes | yes |
| Your own libraries with .NET code | yes | no |
| `main` | a `Terminal.Command`, a `Task`, or what a library runs | a `Terminal.Command` |
| Linux | tested | tested |
| Windows and macOS | not tested | no |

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

## Native programs

```sh
dotelm build --project . --target native --out shop
./shop 4200
```

It is made through C, so `gcc` or `clang` has to be installed. With both, `gcc` is used. The first one takes a minute or
two, because dotelm first makes the compiler for native programs, which is written in Elm. After that a small program
takes one or two seconds.

A program that cannot go on says why and where, in the same words as on .NET, and ends with exit code 3. The codes are in
[codes.md](codes.md):

```text
src/Main.elm:13:5: F001: expected an Int between -9223372036854775808 and 9223372036854775807; found 4294967296 * 4294967296. Use smaller numbers, or a Float. (in Main.area)
```

A program that uses what is missing is not made:

```text
Native programs cannot use this yet: Process.sleep. Leave --target out for a program that .NET runs.
```

`--release` works for every `dotelm build`: nothing is made until every condition is proved or listed as an exception.
