namespace DotElm.Core;

public static class Testing
{
    [Elm("Elm.Kernel.Test.runThunk")]
    public static Result<string, A> RunThunk<A>(Fn<Unit, A> thunk)
    {
        try
        {
            return new Result<string, A>.Ok(thunk.Call(default));
        }
        catch (ElmFault fault)
        {
            return new Result<string, A>.Err(fault.Message);
        }
    }
}
