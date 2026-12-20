using System;
using System.Collections.Generic;
using System.IO;
using System.Linq;
using System.Net.Http;
using System.Net.Http.Headers;
using System.Text;
using System.Threading;
using System.Threading.Tasks;

namespace Termacy.Elm.Core;

/// <summary>A request as an interpreter sees it. <paramref name="Url"/> is as written, and a timeout is in milliseconds.</summary>
public sealed record HttpRequest(
    string Method,
    string Url,
    IReadOnlyList<KeyValuePair<string, string>> Headers,
    HttpBody Body,
    double? Timeout,
    bool Risky
);

/// <summary>What came of a request.</summary>
public abstract record HttpResult
{
    public sealed record BadUrl : HttpResult;

    public sealed record Timeout : HttpResult;

    public sealed record NetworkError : HttpResult;

    /// <summary>An answer, whatever its status. The names of headers are in lower case.</summary>
    public sealed record Answer(
        string Url,
        int Status,
        string Reason,
        IReadOnlyList<KeyValuePair<string, string>> Headers,
        ReadOnlyMemory<byte> Content
    ) : HttpResult;
}

/// <summary>Sends requests. It tells how many bytes have been sent or received, and how many there are when that is known.</summary>
public interface IHttp
{
    Task<HttpResult> Send(
        HttpRequest request,
        Action<long, long> sent,
        Action<long, long?> received,
        CancellationToken stop
    );
}

/// <summary>Requests over the network. One client can serve many programs, and holds no cookies of its own.</summary>
public sealed class SystemHttp(HttpClient client) : IHttp
{
    public async Task<HttpResult> Send(
        HttpRequest request,
        Action<long, long> sent,
        Action<long, long?> received,
        CancellationToken stop
    )
    {
        if (!Uri.TryCreate(client.BaseAddress, request.Url, out var url) || url.Scheme is not ("http" or "https"))
            return new HttpResult.BadUrl();
        using var limit = CancellationTokenSource.CreateLinkedTokenSource(stop);
        if (request.Timeout is > 0 and var timeout)
            limit.CancelAfter(TimeSpan.FromMilliseconds(Math.Min(timeout, int.MaxValue)));
        try
        {
            using var message = new HttpRequestMessage(new HttpMethod(request.Method), url);
            if (request.Body.Content is { } body)
                message.Content = new Told(body, sent);
            foreach (var (name, value) in request.Headers.Append(new("Content-Type", request.Body.Mime)))
                if (name.Equals("Content-Type", StringComparison.OrdinalIgnoreCase))
                {
                    if (message.Content is null || value == "")
                        continue;
                    message.Content.Headers.Remove(name);
                    message.Content.Headers.TryAddWithoutValidation(name, value);
                }
                else if (!message.Headers.TryAddWithoutValidation(name, value))
                    message.Content?.Headers.TryAddWithoutValidation(name, value);
            using var answer = await client.SendAsync(message, HttpCompletionOption.ResponseHeadersRead, limit.Token);
            var size = answer.Content.Headers.ContentLength;
            using var content = new MemoryStream();
            await using (var stream = await answer.Content.ReadAsStreamAsync(limit.Token))
            {
                var buffer = new byte[65536];
                while (await stream.ReadAsync(buffer, limit.Token) is var count and > 0)
                {
                    content.Write(buffer, 0, count);
                    received(content.Length, size);
                }
            }
            return new HttpResult.Answer(
                answer.RequestMessage?.RequestUri?.AbsoluteUri ?? url.AbsoluteUri,
                (int)answer.StatusCode,
                answer.ReasonPhrase ?? "",
                [
                    .. answer
                        .Headers.Concat(answer.Content.Headers)
                        .Select(header =>
                            KeyValuePair.Create(header.Key.ToLowerInvariant(), string.Join(", ", header.Value))
                        ),
                ],
                content.ToArray()
            );
        }
        catch (OperationCanceledException) when (!stop.IsCancellationRequested)
        {
            return new HttpResult.Timeout();
        }
        catch (Exception error) when (error is HttpRequestException or IOException)
        {
            return new HttpResult.NetworkError();
        }
    }

    sealed class Told(ReadOnlyMemory<byte> body, Action<long, long> sent) : HttpContent
    {
        protected override bool TryComputeLength(out long length)
        {
            length = body.Length;
            return true;
        }

        protected override Task SerializeToStreamAsync(Stream stream, System.Net.TransportContext context) =>
            SerializeToStreamAsync(stream, context, default);

        protected override async Task SerializeToStreamAsync(
            Stream stream,
            System.Net.TransportContext context,
            CancellationToken stop
        )
        {
            for (var at = 0; at < body.Length; at += 65536)
            {
                await stream.WriteAsync(body.Slice(at, Math.Min(65536, body.Length - at)), stop);
                sent(Math.Min(at + 65536, body.Length), body.Length);
            }
        }
    }
}

/// <summary>Elm's <c>Http.Header</c>, in the shape of a class made from Elm.</summary>
[ElmType("elm/http@2.0.0 Http.Header")]
public abstract class HttpHeader(int tag) : ElmUnion(tag)
{
    public sealed class Header(string item0, string item1) : HttpHeader(0)
    {
        public readonly string Item0 = item0,
            Item1 = item1;

        public override bool Same(ElmValue other, Equality work) =>
            other is Header that && Item0 == that.Item0 && Item1 == that.Item1;

        public override void Show(Display to)
        {
            to.Text("Header");
            to.Argument(Item0);
            to.Argument(Item1);
        }
    }
}

/// <summary>Elm's <c>Http.Body</c>. <see cref="Content"/> is null when there is none.</summary>
[ElmType("elm/http@2.0.0 Http.Body")]
public sealed class HttpBody : ElmValue
{
    internal HttpBody(string mime, ReadOnlyMemory<byte>? content)
    {
        Mime = mime;
        Content = content;
    }

    public string Mime { get; }
    public ReadOnlyMemory<byte>? Content { get; }

    public override bool Same(ElmValue other, Equality work) =>
        other is HttpBody that
        && Mime == that.Mime
        && Content.HasValue == that.Content.HasValue
        && Content.GetValueOrDefault().Span.SequenceEqual(that.Content.GetValueOrDefault().Span);

    public override void Show(Display to) => to.Text("<internals>");
}

/// <summary>Elm's <c>Http.Part</c>: a name, and a text or a file.</summary>
[ElmType("elm/http@2.0.0 Http.Part")]
public sealed class HttpPart(string name, string fileName, string mime, ReadOnlyMemory<byte> content) : ElmValue
{
    internal (string Name, string FileName, string Mime, ReadOnlyMemory<byte> Content) Held =>
        (name, fileName, mime, content);

    public override bool Same(ElmValue other, Equality work) =>
        other is HttpPart { Held: var that }
        && (name, fileName, mime) == (that.Name, that.FileName, that.Mime)
        && content.Span.SequenceEqual(that.Content.Span);

    public override void Show(Display to) => to.Text("<internals>");
}

[ElmType("elm/http@2.0.0 Elm.Kernel.Http.FormData")]
public sealed class HttpForm(HttpBody body) : ElmValue
{
    internal HttpBody Body => body;

    public override bool Same(ElmValue other, Equality work) => work.Add(body, ((HttpForm)other).Body);

    public override void Show(Display to) => to.Text("<internals>");
}

[ElmType("elm/http@2.0.0 Elm.Kernel.Http.Blob")]
public sealed class HttpBlob(string mime, Bytes bytes) : ElmValue
{
    internal string Mime => mime;
    internal Bytes Bytes => bytes;

    public override bool Same(ElmValue other, Equality work) =>
        other is HttpBlob that && mime == that.Mime && work.Add(bytes, that.Bytes);

    public override void Show(Display to) => to.Text("<internals>");
}

[ElmType("elm/http@2.0.0 Elm.Kernel.Http.RawBytes")]
public sealed class HttpRaw(ReadOnlyMemory<byte> content) : ElmValue
{
    internal ReadOnlyMemory<byte> Content => content;

    public override bool Same(ElmValue other, Equality work) =>
        content.Span.SequenceEqual(((HttpRaw)other).Content.Span);

    public override void Show(Display to) => to.Text("<internals>");
}

/// <summary>Elm's <c>Http.Expect msg</c>: what a result becomes.</summary>
[ElmType("elm/http@2.0.0 Http.Expect")]
public sealed class HttpExpect<M> : ElmValue
{
    internal HttpExpect(Func<HttpRequest, HttpResult, M> read) => Read = read;

    internal Func<HttpRequest, HttpResult, M> Read { get; }

    public override bool Same(ElmValue other, Equality work) => ReferenceEquals(this, other);

    public override void Show(Display to) => to.Text("<internals>");
}

/// <summary>Elm's <c>Http.Resolver x a</c>.</summary>
[ElmType("elm/http@2.0.0 Http.Resolver")]
public sealed class HttpResolver<X, A> : ElmValue
{
    internal HttpResolver(Func<HttpRequest, HttpResult, Result<X, A>> read) => Read = read;

    internal Func<HttpRequest, HttpResult, Result<X, A>> Read { get; }

    public override bool Same(ElmValue other, Equality work) => ReferenceEquals(this, other);

    public override void Show(Display to) => to.Text("<internals>");
}

public static class HttpFunctions
{
    [Elm("Elm.Kernel.Http.emptyBody")]
    public static HttpBody Empty() => new("", null);

    [Elm("Elm.Kernel.Http.pair#textBody")]
    public static HttpBody Body(string mime, string text) =>
        new(mime == "" ? "text/plain;charset=UTF-8" : mime, Encoding.UTF8.GetBytes(text));

    [Elm("Elm.Kernel.Http.pair#bytesBody")]
    public static HttpBody Body(string mime, Bytes bytes) => new(mime, bytes.Memory);

    [Elm("Elm.Kernel.Http.pair#fileBody")]
    public static HttpBody Body(string mime, File file) => new(mime == "" ? file.Mime : mime, file.Content);

    [Elm("Elm.Kernel.Http.pair#formBody")]
    public static HttpBody Body(string mime, HttpForm form) => form.Body;

    [Elm("Elm.Kernel.Http.pair#textPart")]
    public static HttpPart Part(string name, string text) => new(name, null, null, Encoding.UTF8.GetBytes(text));

    [Elm("Elm.Kernel.Http.pair#filePart")]
    public static HttpPart Part(string name, File file) =>
        new(name, file.Name, file.Mime == "" ? "application/octet-stream" : file.Mime, file.Content);

    [Elm("Elm.Kernel.Http.pair#blobPart")]
    public static HttpPart Part(string name, HttpBlob blob) =>
        new(name, "blob", blob.Mime == "" ? "application/octet-stream" : blob.Mime, blob.Bytes.Memory);

    [Elm("Elm.Kernel.Http.bytesToBlob")]
    public static HttpBlob Blob(string mime, Bytes bytes) => new(mime, bytes);

    [Elm("Elm.Kernel.Http.toDataView")]
    public static Bytes View(HttpRaw raw) => new(raw.Content);

    /// <summary>The parts as <c>multipart/form-data</c>. Its boundary is one that no part contains, and is the same every time.</summary>
    [Elm("Elm.Kernel.Http.toFormData")]
    public static HttpForm Form(ElmList<HttpPart> parts)
    {
        var all = parts.ToArray();
        var number = 0;
        string boundary;
        do boundary = $"----ElmFormBoundary{number++:x16}";
        while (all.Any(part => part.Held.Content.Span.IndexOf(Encoding.ASCII.GetBytes(boundary)) >= 0));
        using var made = new MemoryStream();
        void Write(string text) => made.Write(Encoding.UTF8.GetBytes(text));
        static string Quoted(string name) =>
            name.Replace("\r\n", "\n").Replace('\r', '\n').Replace("\n", "%0D%0A").Replace("\"", "%22");
        foreach (var part in all)
        {
            var (name, fileName, mime, content) = part.Held;
            Write($"--{boundary}\r\nContent-Disposition: form-data; name=\"{Quoted(name)}\"");
            if (fileName is not null)
                Write($"; filename=\"{Quoted(fileName)}\"\r\nContent-Type: {mime}");
            Write("\r\n\r\n");
            made.Write(content.Span);
            Write("\r\n");
        }
        Write($"--{boundary}--\r\n");
        return new(new HttpBody($"multipart/form-data; boundary={boundary}", made.ToArray()));
    }

    // ---- What an answer becomes. Elm's own `Response` has a class only in the program, so its constructors are given.

    static R Response<D, R, B>(
        Fn<ElmList<ElmTuple<string, string>>, D> dict,
        Fn<string, R> badUrl,
        R timeout,
        R networkError,
        Fn<D, Fn<long, Fn<string, Fn<string, Fn<B, R>>>>> badStatus,
        Fn<D, Fn<long, Fn<string, Fn<string, Fn<B, R>>>>> goodStatus,
        Func<ReadOnlyMemory<byte>, B> body,
        HttpRequest request,
        HttpResult result
    ) =>
        result switch
        {
            HttpResult.BadUrl => badUrl.Call(request.Url),
            HttpResult.Timeout => timeout,
            HttpResult.Answer answer => Apply.Call5(
                answer.Status is >= 200 and < 300 ? goodStatus : badStatus,
                dict.Call(
                    ElmList<ElmTuple<string, string>>.Of([
                        .. answer.Headers.Select(header => new ElmTuple<string, string>(header.Key, header.Value)),
                    ])
                ),
                answer.Status,
                answer.Reason,
                answer.Url,
                body(answer.Content)
            ),
            _ => networkError,
        };

    static string Text(ReadOnlyMemory<byte> content) =>
        Encoding.UTF8.GetString(content.Span is [0xef, 0xbb, 0xbf, .. var rest] ? rest : content.Span);

    [Elm("Elm.Kernel.Http.expect#stringMessage")]
    public static HttpExpect<M> Expect<D, R, M>(
        Fn<ElmList<ElmTuple<string, string>>, D> dict,
        Fn<string, R> badUrl,
        R timeout,
        R networkError,
        Fn<D, Fn<long, Fn<string, Fn<string, Fn<string, R>>>>> badStatus,
        Fn<D, Fn<long, Fn<string, Fn<string, Fn<string, R>>>>> goodStatus,
        string kind,
        Fn<string, string> toBody,
        Fn<R, M> read
    ) =>
        new(
            (request, result) =>
                read.Call(
                    Response(
                        dict,
                        badUrl,
                        timeout,
                        networkError,
                        badStatus,
                        goodStatus,
                        content => toBody.Call(Text(content)),
                        request,
                        result
                    )
                )
        );

    [Elm("Elm.Kernel.Http.expect#bytesMessage")]
    public static HttpExpect<M> Expect<D, R, M>(
        Fn<ElmList<ElmTuple<string, string>>, D> dict,
        Fn<string, R> badUrl,
        R timeout,
        R networkError,
        Fn<D, Fn<long, Fn<string, Fn<string, Fn<Bytes, R>>>>> badStatus,
        Fn<D, Fn<long, Fn<string, Fn<string, Fn<Bytes, R>>>>> goodStatus,
        string kind,
        Fn<HttpRaw, Bytes> toBody,
        Fn<R, M> read
    ) =>
        new(
            (request, result) =>
                read.Call(
                    Response(
                        dict,
                        badUrl,
                        timeout,
                        networkError,
                        badStatus,
                        goodStatus,
                        content => toBody.Call(new(content)),
                        request,
                        result
                    )
                )
        );

    [Elm("Elm.Kernel.Http.expect#stringResult")]
    public static HttpResolver<X, A> Resolve<D, R, X, A>(
        Fn<ElmList<ElmTuple<string, string>>, D> dict,
        Fn<string, R> badUrl,
        R timeout,
        R networkError,
        Fn<D, Fn<long, Fn<string, Fn<string, Fn<string, R>>>>> badStatus,
        Fn<D, Fn<long, Fn<string, Fn<string, Fn<string, R>>>>> goodStatus,
        string kind,
        Fn<string, string> toBody,
        Fn<R, Result<X, A>> read
    ) =>
        new(
            (request, result) =>
                read.Call(
                    Response(
                        dict,
                        badUrl,
                        timeout,
                        networkError,
                        badStatus,
                        goodStatus,
                        content => toBody.Call(Text(content)),
                        request,
                        result
                    )
                )
        );

    [Elm("Elm.Kernel.Http.expect#bytesResult")]
    public static HttpResolver<X, A> Resolve<D, R, X, A>(
        Fn<ElmList<ElmTuple<string, string>>, D> dict,
        Fn<string, R> badUrl,
        R timeout,
        R networkError,
        Fn<D, Fn<long, Fn<string, Fn<string, Fn<Bytes, R>>>>> badStatus,
        Fn<D, Fn<long, Fn<string, Fn<string, Fn<Bytes, R>>>>> goodStatus,
        string kind,
        Fn<HttpRaw, Bytes> toBody,
        Fn<R, Result<X, A>> read
    ) =>
        new(
            (request, result) =>
                read.Call(
                    Response(
                        dict,
                        badUrl,
                        timeout,
                        networkError,
                        badStatus,
                        goodStatus,
                        content => toBody.Call(new(content)),
                        request,
                        result
                    )
                )
        );

    [Elm("Elm.Kernel.Http.mapExpect")]
    public static HttpExpect<B> Map<A, B>(Fn<A, B> change, HttpExpect<A> expect) =>
        new((request, result) => change.Call(expect.Read(request, result)));

    // ---- Sending. A record's fields come in the order of their names.

    static HttpRequest Request(
        bool risky,
        HttpBody body,
        ElmList<HttpHeader> headers,
        string method,
        Maybe<double> timeout,
        string url
    ) =>
        new(
            method,
            url,
            [
                .. headers
                    .ToArray()
                    .Cast<HttpHeader.Header>()
                    .Select(header => KeyValuePair.Create(header.Item0, header.Item1)),
            ],
            body,
            timeout is Maybe<double>.Just limit ? limit.Item0 : null,
            risky
        );

    [Elm("Elm.Kernel.Http.toTask#result"), Needs(typeof(IHttp))]
    public static Task<X, A> Send<X, A>(
        Unit router,
        Fn<Result<X, A>, Task<X, A>> toTask,
        bool risky,
        HttpBody body,
        HttpResolver<X, A> expect,
        ElmList<HttpHeader> headers,
        string method,
        Maybe<double> timeout,
        Maybe<string> tracker,
        string url
    )
    {
        var request = Request(risky, body, headers, method, timeout, url);
        return new AndThen<X, Result<X, A>, A>(
            toTask,
            Work.Start<X, Result<X, A>>(
                async (services, stop) =>
                    new Result<X, Result<X, A>>.Ok(
                        expect.Read(
                            request,
                            await services.Get<IHttp>().Send(request, (_, _) => { }, (_, _) => { }, stop)
                        )
                    )
            )
        );
    }

    [Elm("Elm.Kernel.Http.toTask#message"), Needs(typeof(IHttp))]
    public static Task<X, Unit> Send<M, P, X>(
        Fn<long, Fn<long, P>> sending,
        Fn<long, Fn<Maybe<long>, P>> receiving,
        Router<M, ElmTuple<string, P>> router,
        Fn<M, Task<X, Unit>> toTask,
        bool risky,
        HttpBody body,
        HttpExpect<M> expect,
        ElmList<HttpHeader> headers,
        string method,
        Maybe<double> timeout,
        Maybe<string> tracker,
        string url
    )
    {
        var request = Request(risky, body, headers, method, timeout, url);
        return new AndThen<X, M, Unit>(
            toTask,
            new Tracked<X, M>(
                async (process, stop) =>
                {
                    // Progress is said on the scheduler, where Elm's code may run, and not after the request was cancelled.
                    void Tell(Func<P> progress)
                    {
                        if (tracker is Maybe<string>.Just name)
                            process.Scheduler.Post(() =>
                            {
                                if (!process.Killed)
                                    router.ToSelf(new(name.Item0, progress()));
                            });
                    }
                    var result = await process
                        .Scheduler.Services.Get<IHttp>()
                        .Send(
                            request,
                            (sent, size) => Tell(() => Apply.Call2(sending, sent, size)),
                            (received, size) =>
                                Tell(() =>
                                    Apply.Call2(
                                        receiving,
                                        received,
                                        size is { } known ? new Maybe<long>.Just(known) : Maybe<long>.Nothing.Value
                                    )
                                ),
                            stop
                        );
                    return () => expect.Read(request, result);
                }
            )
        );
    }

    sealed class Tracked<X, A>(Func<Process, CancellationToken, Task<Func<A>>> work) : Task<X, A>
    {
        internal override Step Run(Process process)
        {
            var running = work(process, process.Stop);
            process.Wait();
            running.ContinueWith(
                done =>
                    process.Scheduler.Post(() =>
                        process.Continue(() => process.Pop<X, A>().Good(done.GetAwaiter().GetResult()()))
                    ),
                CancellationToken.None,
                TaskContinuationOptions.ExecuteSynchronously,
                TaskScheduler.Default
            );
            return null;
        }
    }
}
