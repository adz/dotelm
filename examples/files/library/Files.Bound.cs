// Written by `dotelm bind` from files.bind.json. Change the list and run it again instead of editing this file.

using DotElm;
using DotElm.Core;

[assembly: ElmPackage("example/files@1.0.0")]
[assembly: ElmTypeIs("Files.Failure", typeof(Failure))]
[assembly: ElmTypeIs("Files.Reader", typeof(Handle<global::System.IO.StringReader>))]
[assembly: ElmTypeIs("Files.Names", typeof(global::System.Collections.Generic.Stack<System.String>))]

namespace Example.Files;

[global::System.CodeDom.Compiler.GeneratedCode("dotelm bind", "1")]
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
    public static Result<Failure, long> ToInt(string text) =>
        Bound.Pure(() => (long)(global::Example.Files.DecimalInteger.Parse(text)));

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

    [Elm("Files.attributes"), Effect("files")]
    public static Task<Failure, string> Attributes(string path) =>
        Bound.Blocking(stop => Bound.NameOf(global::System.IO.File.GetAttributes(path)));

    [Elm("Files.same"), Effect("System.String")]
    public static Task<Failure, bool> Same(Maybe<string> a, Maybe<string> b, string comparisonType) =>
        Bound.Blocking(stop =>
            string.Equals(
                Bound.OrNull(a),
                Bound.OrNull(b),
                Bound.Named<global::System.StringComparison>(comparisonType)
            )
        );

    [Elm("Files.distinct")]
    public static Result<Failure, ElmList<string>> Distinct(ElmList<Maybe<string>> source) =>
        Bound.Pure(() =>
            Bound.ListOf(
                Bound.NotNull(
                    global::System.Linq.Enumerable.Distinct<string>(
                        Bound.ArrayOf(source, item0 => Bound.OrNull(item0))
                    ),
                    "Enumerable.Distinct"
                ),
                item0 => Bound.NotNull(item0, "an item of Enumerable.Distinct")
            )
        );

    [Elm("Files.merged")]
    public static Result<Failure, ElmList<ElmTuple<string, long>>> Merged(ElmList<ElmTuple<string, long>> source) =>
        Bound.Pure(() =>
            Bound.ListOf(
                Bound.NotNull(
                    global::System.Linq.Enumerable.ToDictionary<string, int>(
                        Bound.ArrayOf(
                            source,
                            item0 => Bound.EntryOf(item0, key1 => key1, value1 => checked((int)value1))
                        )
                    ),
                    "Enumerable.ToDictionary"
                ),
                item0 =>
                    Bound.PairOf(
                        item0,
                        key1 => Bound.NotNull(key1, "a key of an item of Enumerable.ToDictionary"),
                        value1 => (long)(value1)
                    )
            )
        );

    [Elm("Files.lookUp")]
    public static Result<Failure, long> LookUp(ElmList<ElmTuple<string, long>> dictionary, string key) =>
        Bound.Pure(() =>
            global::System.Collections.Generic.CollectionExtensions.GetValueOrDefault<string, long>(
                Bound.DictionaryOf(dictionary, key0 => key0, value0 => value0),
                key
            )
        );

    [Elm("Files.names"), Effect("System.Collections.Generic.Stack<string>")]
    public static Task<Failure, global::System.Collections.Generic.Stack<string>> Names(
        ElmList<Maybe<string>> collection
    ) =>
        Bound.Blocking(stop =>
            Bound.NotNull(
                new global::System.Collections.Generic.Stack<string>(
                    Bound.ArrayOf(collection, item0 => Bound.OrNull(item0))
                ),
                "Stack<string>..ctor"
            )
        );

    [Elm("Files.topName"), Effect("System.Collections.Generic.Stack<string>")]
    public static Task<Failure, string> TopName(global::System.Collections.Generic.Stack<string> self) =>
        Bound.Blocking(stop => Bound.NotNull(self.Peek(), "Stack<string>.Peek"));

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
