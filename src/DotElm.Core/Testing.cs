namespace DotElm.Core;

public static class Testing
{
    public static System.Action<ElmFault> Faulted { get; set; }
    public static System.Action<string> PhaseChanged { get; set; }
    public static System.Action<string> Sampled { get; set; }

    /// Says whether shrinking may take another step.
    public static System.Func<bool> Shrinking { get; set; }

    public static System.Action<string, string> Recorded { get; set; }

    /// The program whose tests run, for what needs to know its libraries.
    public static System.Reflection.Assembly Program { get; set; }

    /// The seed that was asked for, for tests that make more than values from it.
    public static long Seed { get; set; }

    /// Gives a snapshot to the program that runs the tests, or says that none is listening.
    [Elm("Elm.Kernel.Test.record")]
    public static bool Record(string name, string content)
    {
        Recorded?.Invoke(name, content);
        return Recorded != null;
    }

    [Elm("Elm.Kernel.Test.phase")]
    public static Unit Phase(string phase)
    {
        PhaseChanged?.Invoke(phase);
        return default;
    }

    [Elm("Elm.Kernel.Test.sample")]
    public static Unit Sample<A>(A value)
    {
        Sampled?.Invoke(Display.Of(value));
        return default;
    }

    /// The next smaller value to try, or none once the limit is reached, which keeps the smallest failure found so far.
    [Elm("Elm.Kernel.Test.shrinkStep")]
    public static Maybe<A> ShrinkStep<A>(Maybe<A> next) =>
        next is Maybe<A>.Just && Shrinking?.Invoke() == false ? Maybe<A>.Nothing.Value : next;

    [Elm("Elm.Kernel.Test.runThunk")]
    public static Result<string, A> RunThunk<A>(Fn<Unit, A> thunk)
    {
        try
        {
            return new Result<string, A>.Ok(thunk.Call(default));
        }
        catch (ElmFault fault)
        {
            Faulted?.Invoke(fault);
            return new Result<string, A>.Err(fault.Message);
        }
    }
}
