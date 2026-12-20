using Termacy.Elm;
using Termacy.Elm.Core;

[assembly: ElmPackage("example/terminal@1.0.0")]

namespace Example.Terminal;

public interface ITerminal
{
    string[] Arguments { get; }
    ValueTask<string?> ReadLine(CancellationToken stop);
    ValueTask<string> ReadAll(CancellationToken stop);
    ValueTask Write(string text, bool error, CancellationToken stop);
}

// Only a closed output pipe ends a command successfully; other I/O faults remain errors.
public sealed class ClosedOutput : IOException;

public sealed partial class SystemTerminal(string[] arguments) : ITerminal, IDisposable
{
    readonly StreamReader input = new(Console.OpenStandardInput(), System.Text.Encoding.UTF8);
    readonly StreamWriter output = Output(1),
        errors = Output(2);
    bool outputClosed,
        errorsClosed;

    static StreamWriter Output(int descriptor)
    {
        // Console's writer silently discards EPIPE, so it cannot stop a streaming command.
        var handle = OperatingSystem.IsWindows() ? GetStdHandle(descriptor == 1 ? -11 : -12) : descriptor;
        return new StreamWriter(
            new FileStream(new Microsoft.Win32.SafeHandles.SafeFileHandle(handle, false), FileAccess.Write, 1, false),
            new System.Text.UTF8Encoding(false)
        );
    }

    [System.Runtime.InteropServices.LibraryImport("kernel32.dll")]
    private static partial nint GetStdHandle(int which);

    public void Dispose()
    {
        input.Dispose();
        if (!outputClosed)
            output.Dispose();
        if (!errorsClosed)
            errors.Dispose();
    }

    public string[] Arguments => arguments;

    public ValueTask<string?> ReadLine(CancellationToken stop) => input.ReadLineAsync(stop);

    public ValueTask<string> ReadAll(CancellationToken stop) => new(input.ReadToEndAsync(stop));

    public async ValueTask Write(string text, bool error, CancellationToken stop)
    {
        var writer = error ? errors : output;
        try
        {
            await writer.WriteAsync(text.AsMemory(), stop);
            await writer.FlushAsync(stop);
        }
        catch (IOException problem)
        {
            // A failed flush retains buffered characters; disposing must not retry it.
            writer.BaseStream.Dispose();
            if (error)
                errorsClosed = true;
            else
                outputClosed = true;
            var code = problem.HResult & 0xffff;
            if (OperatingSystem.IsWindows() ? code is 109 or 232 : code == 32)
                throw new ClosedOutput();
            throw;
        }
    }
}

public sealed class SimulatedTerminal(string[] arguments, string input) : ITerminal
{
    readonly StringReader reader = new(input);
    readonly System.Text.StringBuilder output = new(),
        errors = new();
    public string[] Arguments => arguments;
    public string Output => output.ToString();
    public string Errors => errors.ToString();
    public int LineReads { get; private set; }
    public int WholeReads { get; private set; }

    public ValueTask<string?> ReadLine(CancellationToken stop)
    {
        stop.ThrowIfCancellationRequested();
        LineReads++;
        return ValueTask.FromResult(reader.ReadLine());
    }

    public ValueTask<string> ReadAll(CancellationToken stop)
    {
        stop.ThrowIfCancellationRequested();
        WholeReads++;
        return ValueTask.FromResult(reader.ReadToEnd());
    }

    public ValueTask Write(string text, bool error, CancellationToken stop)
    {
        stop.ThrowIfCancellationRequested();
        (error ? errors : output).Append(text);
        return ValueTask.CompletedTask;
    }
}

[ElmType("Terminal.Command")]
public sealed class Command(Termacy.Elm.Core.Task<string, long> work) : ElmValue, IElmProgram
{
    public override bool Same(ElmValue other, Equality equality) => ReferenceEquals(this, other);

    public override void Show(Display to) => to.Text("<internals>");

    public async System.Threading.Tasks.Task<int> Run(Services services, CancellationToken stop)
    {
        try
        {
            var result = await Work.Run(work, services, stop);
            if (result is Result<string, long>.Ok ok)
                return checked((int)ok.Item0);
            await services.Get<ITerminal>().Write(((Result<string, long>.Err)result).Item0 + "\n", true, stop);
            return 1;
        }
        catch (ClosedOutput)
        {
            return 0;
        }
        catch (IOException)
        {
            return 1;
        }
    }
}

public static class Terminal
{
    static Termacy.Elm.Core.Task<string, A> IO<A>(Func<ITerminal, CancellationToken, ValueTask<A>> work) =>
        Work.Start<string, A>(
            async (services, stop) =>
            {
                try
                {
                    return new Result<string, A>.Ok(await work(services.Get<ITerminal>(), stop));
                }
                catch (ClosedOutput)
                {
                    throw;
                }
                catch (IOException problem)
                {
                    return new Result<string, A>.Err(problem.Message);
                }
            }
        );

    [Elm("Terminal.command"), Needs(typeof(ITerminal))]
    public static Command Command(Termacy.Elm.Core.Task<string, long> work) => new(work);

    [Elm("Terminal.arguments"), Needs(typeof(ITerminal))]
    public static Termacy.Elm.Core.Task<string, ElmList<string>> Arguments() =>
        IO<ElmList<string>>((terminal, _) => ValueTask.FromResult(ElmList<string>.Of(terminal.Arguments)));

    [Elm("Terminal.readLine"), Needs(typeof(ITerminal))]
    public static Termacy.Elm.Core.Task<string, Maybe<string>> ReadLine() =>
        IO<Maybe<string>>(
            async (terminal, stop) =>
                await terminal.ReadLine(stop) is string line
                    ? new Maybe<string>.Just(line)
                    : Maybe<string>.Nothing.Value
        );

    [Elm("Terminal.readAll"), Needs(typeof(ITerminal))]
    public static Termacy.Elm.Core.Task<string, string> ReadAll() =>
        IO<string>((terminal, stop) => terminal.ReadAll(stop));

    static Termacy.Elm.Core.Task<string, Unit> Write(string text, bool error) =>
        IO<Unit>(
            async (terminal, stop) =>
            {
                await terminal.Write(text, error, stop);
                return default;
            }
        );

    [Elm("Terminal.write"), Needs(typeof(ITerminal))]
    public static Termacy.Elm.Core.Task<string, Unit> Write(string text) => Write(text, false);

    [Elm("Terminal.writeError"), Needs(typeof(ITerminal))]
    public static Termacy.Elm.Core.Task<string, Unit> WriteError(string text) => Write(text, true);
}
