// Written by `dotelm bind` from files.bind.json. Change the list and run it again instead of editing this file.

using DotElm;
using DotElm.Core;

[assembly: ElmPackage("example/files@1.0.0")]
[assembly: ElmTypeIs("Files.Failure", typeof(Failure))]
[assembly: ElmTypeIs("Files.Reader", typeof(Handle<global::System.IO.StringReader>))]

namespace Example.Files;

public static class FilesBindings
{
    [Elm("Files.failureName")]
    public static string FailureName(Failure failure) => failure.Name;

    [Elm("Files.failureCode")]
    public static long FailureCode(Failure failure) => failure.Code;

    [Elm("Files.failureMessage")]
    public static string FailureMessage(Failure failure) => failure.Message;

    [Elm("Files.combine")]
    public static Result<Failure, string> Combine(string path1, string path2) =>
        Bound.Pure(() => Bound.NotNull(global::System.IO.Path.Combine(path1, path2), "Path.Combine"));

    [Elm("Files.extension")]
    public static Result<Failure, Maybe<string>> Extension(Maybe<string> path) =>
        Bound.Pure(() => Bound.MaybeOf(global::System.IO.Path.GetExtension(Bound.OrNull(path))));

    [Elm("Files.toInt")]
    public static Result<Failure, long> ToInt(string s) =>
        Bound.Pure(() => (long)(int.Parse(s)));

    [Elm("Files.larger")]
    public static long Larger(long val1, long val2) =>
        global::System.Math.Max(val1, val2);

    [Elm("Files.readText"), Effect("files")]
    public static Task<Failure, string> ReadText(string path) =>
        Bound.Start(async stop =>
            Bound.NotNull(await global::System.IO.File.ReadAllTextAsync(path, stop), "File.ReadAllTextAsync")
        );

    [Elm("Files.writeText"), Effect("files")]
    public static Task<Failure, Unit> WriteText(string path, Maybe<string> contents) =>
        Bound.Start(stop => Bound.Done(global::System.IO.File.WriteAllTextAsync(path, Bound.OrNull(contents), stop)));

    [Elm("Files.exists"), Effect("files")]
    public static Task<Failure, bool> Exists(Maybe<string> path) =>
        Bound.Blocking(stop => global::System.IO.File.Exists(Bound.OrNull(path)));

    [Elm("Files.files"), Effect("files")]
    public static Task<Failure, ElmList<string>> Files(string path) =>
        Bound.Blocking(stop =>
            Bound.ListOf(
                Bound.NotNull(global::System.IO.Directory.EnumerateFiles(path), "Directory.EnumerateFiles"),
                item0 => Bound.NotNull(item0, "an item of Directory.EnumerateFiles")
            )
        );

    [Elm("Files.join")]
    public static Result<Failure, string> Join(Maybe<string> separator, ElmList<Maybe<string>> values) =>
        Bound.Pure(() =>
            Bound.NotNull(
                string.Join(Bound.OrNull(separator), Bound.ArrayOf(values, item0 => Bound.OrNull(item0))),
                "String.Join"
            )
        );

    [Elm("Files.variable"), Effect("environment")]
    public static Task<Failure, Maybe<string>> Variable(string variable) =>
        Bound.Blocking(stop => Bound.MaybeOf(global::System.Environment.GetEnvironmentVariable(variable)));

    [Elm("Files.reader"), Effect("System.IO.StringReader")]
    public static Task<Failure, Handle<global::System.IO.StringReader>> Reader(string s) =>
        Bound.Open(
            Bound.OwnThread(stop => Bound.NotNull(new global::System.IO.StringReader(s), "StringReader..ctor")),
            Sharing.OneAtATime
        );

    [Elm("Files.readLine"), Effect("System.IO.StringReader")]
    public static Task<Failure, Maybe<string>> ReadLine(Handle<global::System.IO.StringReader> self) =>
        Bound.Blocking(stop => Bound.MaybeOf(self.Value.ReadLine()), self);

    [Elm("Files.closeReader"), Effect("System.IO.StringReader")]
    public static Task<Failure, Unit> CloseReader(Handle<global::System.IO.StringReader> self) =>
        Bound.Close(self);
}
