using System;
using System.Collections.Generic;
using System.Linq;
using System.Text;
using System.Threading;
using System.Threading.Tasks;

namespace Termacy.Elm.Core;

/// <summary>Elm's <c>File</c>: a name, a type such as <c>text/plain</c>, what is in it, and when that last changed.</summary>
[ElmType("elm/file@1.0.5 File.File")]
public sealed class File(string name, string mime, ReadOnlyMemory<byte> content, DateTimeOffset changed) : ElmValue
{
    public string Name => name;
    public string Mime => mime;
    public ReadOnlyMemory<byte> Content => content;
    public DateTimeOffset Changed => changed;

    public override bool Same(ElmValue other, Equality work) =>
        other is File that
        && (name, mime, changed) == (that.Name, that.Mime, that.Changed)
        && content.Span.SequenceEqual(that.Content.Span);

    public override void Show(Display to) => to.Text("<internals>");
}

/// <summary>How the person using a program gives it files and takes files from it. Each kind of host has its own.</summary>
public interface IFiles
{
    /// <summary>Asks for a file of one of these types, or for several. Nobody has to choose any, and then this never finishes.</summary>
    Task<IReadOnlyList<File>> Choose(IReadOnlyList<string> mimes, bool several, CancellationToken stop);
    Task Save(string name, string mime, ReadOnlyMemory<byte> content, CancellationToken stop);
    Task SaveFrom(string url, CancellationToken stop);
}

public static class FileFunctions
{
    /// <summary>Accepts a value that a host made with <c>Json.Outside(file)</c>.</summary>
    [Elm("Elm.Kernel.File.decoder")]
    public static Decoder<File> Decoder() =>
        new(value =>
            value.Held is File file ? new Found<File>(file, null) : new Problem.Failure("Expecting a FILE", value)
        );

    [Elm("Elm.Kernel.File.name")]
    public static string Name(File file) => file.Name;

    [Elm("Elm.Kernel.File.mime")]
    public static string Mime(File file) => file.Mime;

    [Elm("Elm.Kernel.File.size")]
    public static long Size(File file) => file.Content.Length;

    [Elm("Elm.Kernel.File.lastModified")]
    public static P Changed<P>(Fn<long, P> fromMilliseconds, File file) =>
        fromMilliseconds.Call(file.Changed.ToUnixTimeMilliseconds());

    /// <summary>UTF-8, without the mark that some programs put first.</summary>
    [Elm("Elm.Kernel.File.toString")]
    public static Task<X, string> Text<X>(File file) =>
        Work.Now<X, string>(_ =>
            Encoding.UTF8.GetString(file.Content.Span is [0xef, 0xbb, 0xbf, .. var rest] ? rest : file.Content.Span)
        );

    [Elm("Elm.Kernel.File.toBytes")]
    public static Task<X, Bytes> Bytes<X>(File file) => Work.Now<X, Bytes>(_ => new Bytes(file.Content));

    [Elm("Elm.Kernel.File.toUrl")]
    public static Task<X, string> Url<X>(File file) =>
        Work.Now<X, string>(_ =>
            $"data:{(file.Mime == "" ? "application/octet-stream" : file.Mime)};base64,{Convert.ToBase64String(file.Content.Span)}"
        );

    [Elm("Elm.Kernel.File.uploadOne"), Needs(typeof(IFiles))]
    public static Task<X, File> Choose<X>(ElmList<string> mimes) => Chosen<X, File>(mimes, false, files => files[0]);

    [Elm("Elm.Kernel.File.uploadOneOrMore"), Needs(typeof(IFiles))]
    public static Task<X, ElmTuple<File, ElmList<File>>> ChooseSeveral<X>(ElmList<string> mimes) =>
        Chosen<X, ElmTuple<File, ElmList<File>>>(mimes, true, files =>
            new(files[0], ElmList<File>.Of([.. files.Skip(1)]))
        );

    static Task<X, A> Chosen<X, A>(ElmList<string> mimes, bool several, Func<IReadOnlyList<File>, A> result) =>
        Work.Start<X, A>(
            async (services, stop) =>
                new Result<X, A>.Ok(result(await services.Get<IFiles>().Choose(mimes.ToArray(), several, stop)))
        );

    // ---- A download ends without a result, and whatever was to follow it does not happen.

    [Elm("Elm.Kernel.File.downloadUrl"), Needs(typeof(IFiles))]
    public static Task<X, Never> Download<X>(string url) => new Last<X>((files, stop) => files.SaveFrom(url, stop));

    [Elm("Elm.Kernel.File.download#string"), Needs(typeof(IFiles))]
    public static Task<X, Never> Download<X>(string name, string mime, string text) =>
        new Last<X>((files, stop) => files.Save(name, mime, Encoding.UTF8.GetBytes(text), stop));

    [Elm("Elm.Kernel.File.download#bytes"), Needs(typeof(IFiles))]
    public static Task<X, Never> Download<X>(string name, string mime, SafeBytes bytes) =>
        new Last<X>((files, stop) => files.Save(name, mime, bytes.Bytes.Memory, stop));

    [Elm("Elm.Kernel.File.makeBytesSafeForInternetExplorer")]
    public static SafeBytes Safe(Bytes bytes) => new(bytes);

    sealed class Last<X>(Func<IFiles, CancellationToken, Task> work) : Task<X, Never>
    {
        internal override Step Run(Process process)
        {
            var running = work(process.Scheduler.Services.Get<IFiles>(), process.Stop);
            process.Wait();
            running.ContinueWith(
                done =>
                    process.Scheduler.Post(() =>
                        process.Continue(() =>
                        {
                            done.GetAwaiter().GetResult();
                            return null;
                        })
                    ),
                CancellationToken.None,
                TaskContinuationOptions.ExecuteSynchronously,
                TaskScheduler.Default
            );
            return null;
        }
    }
}

[ElmType("elm/file@1.0.5 Elm.Kernel.File.SafeBytes")]
public sealed class SafeBytes(Bytes bytes) : ElmValue
{
    internal Bytes Bytes => bytes;

    public override bool Same(ElmValue other, Equality work) => ReferenceEquals(this, other);

    public override void Show(Display to) => to.Text("<internals>");
}
