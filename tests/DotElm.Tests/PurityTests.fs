module DotElm.Tests.PurityTests

open System
open System.IO
open System.Reflection
open DotElm.Cli
open Xunit

let private fixture = """
using System;
using System.IO;
using System.Collections.Generic;
using System.Globalization;
using System.Text;
using System.Net.Http;
using System.Runtime.CompilerServices;
using System.Runtime.InteropServices;
using System.Threading;
using System.Threading.Tasks;

public interface IPrice { int Read(); }
public class Box : IPrice
{
    public int Value;
    public virtual int Read() => Value;
}
public sealed class Quoted : Box
{
    public override int Read() => 42;
}
public sealed class Dated : Box
{
    public override int Read() => DateTime.UtcNow.Year;
}
public interface IDate { static abstract long Read(); }
public struct DateSource : IDate
{
    public static long Read() => DateTime.UtcNow.Ticks;
}
public static class ThreadState
{
    [ThreadStatic] static readonly int Number = 42;
    public static int Read() => Number;
}
public static class Catalog
{
    static readonly long Stamp = DateTime.UtcNow.Ticks;
    public static long Read() => Stamp;
}
public class ImmutableBase
{
    public readonly int Number;
    protected ImmutableBase(int number) => Number = number;
    public virtual int Read() => Number;
}
public sealed class Immutable : ImmutableBase
{
    public Immutable(int number) : base(number) { }
    public override int Read() => Number + 1;
}
public sealed class MutableChild : ImmutableBase
{
    public int Mutable;
    public MutableChild() : base(0) { }
    public override int Read() => Mutable;
}
public sealed class MutableContents
{
    public readonly StringBuilder Text = new();
}
public static class Singleton
{
    static ImmutableBase Value;
    static Singleton() { Value = new Immutable(42); }
    public static int Read() => Value.Read();
}
public static class StaticTraps
{
    static readonly int[] Array = new[] { 42 };
    static readonly List<int> List = new();
    static readonly Dictionary<int, int> Dictionary = new();
    static readonly IPrice Interface = new Quoted();
    static readonly MutableContents Wrapped = new();
    static readonly ImmutableBase Child = new MutableChild();
    static readonly Lazy<string> Lazy = new(() => File.ReadAllText("data"));
    static int Number = 42;
    static int ThroughAddress = 42;
    static readonly ImmutableBase UnknownClass = Create();
    static ImmutableBase Create() => new MutableChild();
    public static int ReadArray() => Array[0];
    public static int ReadList() => List.Count;
    public static int ReadDictionary() => Dictionary.Count;
    public static IPrice ReadInterface() => Interface;
    public static int ReadWrapped() => Wrapped.Text.Length;
    public static int ReadChild() => Child.Read();
    public static string ReadLazy() => Lazy.Value;
    public static int ReadNumber() => Number;
    public static void SetNumber(int value) => Number = value;
    public static int ReadThroughAddress() => ThroughAddress;
    public static void SetThroughAddress() => Prices.WriteReference(ref ThroughAddress);
    public static int ReadUnknownClass() => UnknownClass.Read();
}
public static class StaticCallbacks
{
    static readonly Func<int> Read = new Func<int>(Number);
    static readonly Func<int> ReadClock = new Func<int>(Clock);
    static int Number() => 42;
    static int Clock() => DateTime.UtcNow.Year;
    public static int Call() => Read();
    public static int CallClock() => ReadClock();
}
public static class DisabledBranch
{
    static readonly bool Flag = false;
    static readonly Dated Missing = null;
    public static int Read() => Flag ? DateTime.UtcNow.Year : 42;
    public static int Call() => Missing.Read();
}
public static class ClockAndValue
{
    static long Stamp = DateTime.UtcNow.Ticks;
    public static long Read() => Stamp;
}
public static class Prices
{
    static int Cache;
    static readonly Box Shared = new Box();

    public static string Of(string path) => Load(path);
    static string Load(string path) => File.ReadAllText(path);
    public static string Folder() => Directory.GetCurrentDirectory();
    public static Task<string> Network(HttpClient client, string url) => client.GetStringAsync(url);
    public static long Clock() => DateTime.UtcNow.Ticks;
    public static int Chance() => Random.Shared.Next();
    public static string Log(string text) { Console.WriteLine(text); return text; }
    public static string EnvironmentValue(string name) => Environment.GetEnvironmentVariable(name);
    public static long Initializer() => Catalog.Read();
    public static int Start(Thread thread) { thread.Start(); return 1; }
    public static int ThreadLocal() => ThreadState.Read();
    public static int OwnSingleton() => Singleton.Read();
    public static int SharedDelegate() => StaticCallbacks.Call();
    public static int SharedDelegateEffect() => StaticCallbacks.CallClock();
    public static int NoFlag() => DisabledBranch.Read();
    public static int NoReceiver() => DisabledBranch.Call();
    public static long ChangingInitializer() => ClockAndValue.Read();
    public static string InvariantFormat(int value) => value.ToString(CultureInfo.InvariantCulture);
    public static string Decode(byte[] bytes) => Encoding.UTF8.GetString(bytes);
    public static string Combine(string left, string right) => Path.Combine(left, right);
    public static string Extension(string path) => Path.GetExtension(path);
    public static int ExceptionText(int count) { ArgumentOutOfRangeException.ThrowIfNegative(count); return count; }
    public static object NullValue() => DBNull.Value;
    public static decimal Divide(decimal left, decimal right) => left / right;
    public static bool Ordinal(string left, string right) => left == right;
    public static int AfterNullCall()
    {
        Box value = null;
        value.Read();
        return DateTime.UtcNow.Year;
    }
    public static int Save(int value) => Cache = value;
    public static int SaveThroughReference() => WriteReference(ref Cache);
    public static int Cached() => Cache;
    public static int SharedValue() => Shared.Value;
    public static int LazyValue(Lazy<int> value) => value.Value;
    public static int Reflect() => typeof(Prices).GetMethods().Length;
    public static unsafe int Stack()
    {
        int* storage = stackalloc int[1];
        return *storage;
    }
    public static int Call(Func<int> read) => read();
    public static int UnknownClass(IPrice item) => item.Read();
    public static int Fill(int[] values) { values[0] = 2; return values[0]; }
    public static int Change(Box value) => ChangeHelper(value);
    static int ChangeHelper(Box value) => value.Value = 7;
    public static int WriteReference(ref int value) => value = 7;
    public static int OwnReference() { int value = 0; return WriteReference(ref value); }
    public static int OwnArray() { int[] values = new int[3]; values[1] = 7; return values[1]; }
    public static int OwnObject() => ChangeHelper(new Box());
    public static int OwnVirtual() { Box value = new Quoted(); return value.Read(); }
    public static int OwnInterface() { IPrice value = new Quoted(); return value.Read(); }
    public static int VirtualEffect() { Box value = new Dated(); return value.Read(); }
    public static int InterfaceEffect() { IPrice value = new Dated(); return value.Read(); }
    public static int VirtualDelegateEffect() { Box value = new Dated(); return new Func<int>(value.Read)(); }
    public static int OwnDelegate(int number) => new Func<int>(() => number + 1)();
    public static int LocalEffect()
    {
        Func<int> run = new Func<int>(StartTime);
        return run();
    }
    static int StartTime() => DateTime.UtcNow.Year;
    public static int Generic(int count) => Recur<int>(count);
    static int Recur<T>(int count) => count < 1 ? 0 : 1 + Recur<T>(count - 1);
    public static long GenericEffect() => DatedNumber<int>();
    static long DatedNumber<T>() => DateTime.UtcNow.Ticks;
    public static long GenericStaticEffect() => StaticRead<DateSource>();
    static long StaticRead<T>() where T : IDate => T.Read();
    public static int Throws() => throw new Exception("The same error every time");
    public static int Parse(string text) => int.Parse(text);
    public static string Format(int value) => value.ToString();
    public static int Compare(string left, string right) => string.Compare(left, right);
    public static async Task<long> AsyncClock() { await Task.Yield(); return DateTime.UtcNow.Ticks; }
    public static async Task<int> AsyncValue() { await Task.Yield(); return 42; }
    public static int InBranch(bool flag, Box external)
    {
        Box value = new Box();
        if (flag) value = external;
        return ChangeHelper(value);
    }
    public static int InUnwitnessedCatch(int value)
    {
        try { return value + 1; }
        catch (IOException) { Console.WriteLine("unexpected"); return 0; }
    }
    public static int InFinally(Box external)
    {
        try { return 42; }
        finally { ChangeHelper(external); }
    }
    [DllImport("libc")] public static extern int getpid();
    [MethodImpl(MethodImplOptions.InternalCall)] public static extern int UnreadBody();
}
"""

let private project = """
<Project Sdk="Microsoft.NET.Sdk">
  <PropertyGroup>
    <TargetFramework>net10.0</TargetFramework><Optimize>true</Optimize><AllowUnsafeBlocks>true</AllowUnsafeBlocks>
  </PropertyGroup>
</Project>
"""

let private withAssembly (source: string) inspect =
    let folder = Directory.CreateTempSubdirectory "dotelm-purity"
    let context = new System.Runtime.Loader.AssemblyLoadContext("purity-fixture", isCollectible = true)
    try
        File.WriteAllText(Path.Combine(folder.FullName, "Prices.csproj"), project)
        File.WriteAllText(Path.Combine(folder.FullName, "Prices.cs"), source)
        let built = Libraries.assembly folder.FullName |> Host.run |> Result.defaultWith failwith |> Option.get
        use stream = File.OpenRead built
        inspect (context.LoadFromStream stream)
    finally
        context.Unload()
        folder.Delete true

let private prices = lazy (
    withAssembly fixture (fun assembly ->
        let kind = assembly.GetType("Prices", throwOnError = true)
        kind.GetMethods(BindingFlags.Public ||| BindingFlags.Static)
        |> Array.map (fun method -> method.Name, Purity.inspect method)
        |> Map.ofArray))

let private check name = prices.Value[name]

[<Theory>]
[<InlineData("Of", "Prices.Of → Prices.Load → File.ReadAllText", "uses files")>]
[<InlineData("Folder", "Prices.Folder → Directory.GetCurrentDirectory", "uses files")>]
[<InlineData("Network", "Prices.Network → HttpClient.GetStringAsync", "uses the network")>]
[<InlineData("Clock", "Prices.Clock → DateTime.get_UtcNow", "reads the clock")>]
[<InlineData("Chance", "Prices.Chance → Random.get_Shared", "uses chance")>]
[<InlineData("Log", "Prices.Log → Console.WriteLine", "uses the console")>]
[<InlineData("EnvironmentValue", "Prices.EnvironmentValue → Environment.GetEnvironmentVariable", "environment")>]
[<InlineData("Initializer", "Prices.Initializer → Catalog.Read → Catalog..cctor → DateTime.get_UtcNow", "clock")>]
[<InlineData("Start", "Prices.Start → Thread.Start", "threads")>]
[<InlineData("ThreadLocal", "Prices.ThreadLocal → ThreadState.Read", "reads thread-local static field")>]
[<InlineData("ChangingInitializer", "Prices.ChangingInitializer → ClockAndValue.Read → ClockAndValue..cctor", "clock")>]
[<InlineData("Save", "Prices.Save", "writes static field Prices.Cache")>]
[<InlineData(
    "SaveThroughReference", "Prices.SaveThroughReference → Prices.WriteReference", "static field Prices.Cache"
)>]
[<InlineData("Fill", "Prices.Fill", "writes an array supplied by the caller")>]
[<InlineData("Change", "Prices.Change → Prices.ChangeHelper", "writes an object supplied by the caller")>]
[<InlineData("WriteReference", "Prices.WriteReference", "writes a location supplied by the caller")>]
[<InlineData("Parse", "Prices.Parse → Int32.Parse", "language settings")>]
[<InlineData("Format", "Prices.Format → Int32.ToString", "language settings")>]
[<InlineData("Compare", "Prices.Compare → String.Compare", "language settings")>]
[<InlineData("AsyncClock", "Prices.AsyncClock → <AsyncClock>d__", "reads the clock")>]
[<InlineData("getpid", "Prices.getpid", "calls native code")>]
[<InlineData("LocalEffect", "Prices.LocalEffect → Prices.StartTime → DateTime.get_UtcNow", "clock")>]
[<InlineData("SharedDelegateEffect", "Prices.SharedDelegateEffect → StaticCallbacks.CallClock → StaticCallbacks.Clock",
              "clock")>]
[<InlineData("VirtualEffect", "Prices.VirtualEffect → Dated.Read → DateTime.get_UtcNow", "clock")>]
[<InlineData("InterfaceEffect", "Prices.InterfaceEffect → Dated.Read → DateTime.get_UtcNow", "clock")>]
[<InlineData("VirtualDelegateEffect", "Prices.VirtualDelegateEffect → Dated.Read → DateTime.get_UtcNow", "clock")>]
[<InlineData("GenericEffect", "Prices.GenericEffect → Prices.DatedNumber → DateTime.get_UtcNow", "clock")>]
[<InlineData("GenericStaticEffect", "Prices.GenericStaticEffect → Prices.StaticRead → DateSource.Read", "clock")>]
[<InlineData("InBranch", "Prices.InBranch → Prices.ChangeHelper", "supplied by the caller")>]
let ``known effects include the path to them`` name path reason =
    match check name with
    | Purity.Answer.NotPure(found, why) ->
        Assert.StartsWith(path, String.concat " → " found)
        Assert.Contains(reason, why)
    | other -> failwithf "%s: expected an effect but found %A" name other

[<Theory>]
[<InlineData("Cached", "Prices.Cached", "static field Prices.Cache")>]
[<InlineData("SharedValue", "Prices.SharedValue", "static field Prices.Shared")>]
[<InlineData("LazyValue", "Prices.LazyValue → Lazy`1.get_Value", "lazy state")>]
[<InlineData("Reflect", "Prices.Reflect → Type.", "reflection")>]
[<InlineData("Stack", "Prices.Stack", "initialization is unknown")>]
[<InlineData("UnknownClass", "Prices.UnknownClass → IPrice.Read", "unknown class")>]
[<InlineData("Call", "Prices.Call → Func`1.Invoke", "unknown origin")>]
[<InlineData("UnreadBody", "Prices.UnreadBody", "no .NET code")>]
[<InlineData("AsyncValue", "Prices.AsyncValue", "async state machine")>]
[<InlineData("InUnwitnessedCatch", "Prices.InUnwitnessedCatch → Console.WriteLine", "exception path")>]
let ``unread behavior is not evidence of purity`` name path reason =
    match check name with
    | Purity.Answer.NotKnown(found, why) ->
        Assert.StartsWith(path, String.concat " → " found)
        Assert.Contains(reason, why)
    | other -> failwithf "%s: expected an unknown but found %A" name other

[<Theory>]
[<InlineData("OwnArray")>]
[<InlineData("OwnObject")>]
[<InlineData("OwnVirtual")>]
[<InlineData("OwnInterface")>]
[<InlineData("OwnDelegate")>]
[<InlineData("OwnReference")>]
[<InlineData("Generic")>]
[<InlineData("Throws")>]
[<InlineData("OwnSingleton")>]
[<InlineData("SharedDelegate")>]
[<InlineData("InvariantFormat")>]
[<InlineData("Decode")>]
[<InlineData("Combine")>]
[<InlineData("Extension")>]
[<InlineData("ExceptionText")>]
[<InlineData("NullValue")>]
[<InlineData("Divide")>]
[<InlineData("Ordinal")>]
[<InlineData("AfterNullCall")>]
[<InlineData("NoFlag")>]
[<InlineData("NoReceiver")>]
let ``only local changes and known calls can be pure`` name = Assert.Equal(Purity.Answer.Pure, check name)

[<Fact>]
let ``static values with mutable or unknown contents are not proved pure`` () =
    withAssembly fixture (fun assembly ->
        let traps = assembly.GetType("StaticTraps").GetMethods(BindingFlags.Public ||| BindingFlags.Static)
        for method in traps do
            if method.Name.StartsWith "Read" then
                match Purity.inspect method with
                | Purity.Answer.NotKnown(_, why) -> Assert.Contains("reads static field StaticTraps.", why)
                | other -> failwithf "%s: expected an unknown but found %A" method.Name other)

[<Fact>]
let ``a finally block is not skipped when the try returns`` () =
    match check "InFinally" with
    | Purity.Answer.NotPure(path, why) ->
        Assert.Equal<string list>([ "Prices.InFinally"; "Prices.ChangeHelper" ], path)
        Assert.Contains("supplied by the caller", why)
    | other -> failwithf "The finally block writes to the caller's object: %A" other

[<Fact>]
let ``a module initializer can run before a method with no calls`` () =
    let source = """
public static class Catalog {
    [System.Runtime.CompilerServices.ModuleInitializer]
    public static void Start() => System.Console.WriteLine("starting");
    public static int Price() => 42;
}
"""
    let answer = withAssembly source (fun assembly -> assembly.GetType("Catalog").GetMethod("Price") |> Purity.inspect)
    match answer with
    | Purity.Answer.NotPure(path, why) ->
        Assert.Equal<string list>([ "Catalog.Price"; "<Module>..cctor"; "Catalog.Start"; "Console.WriteLine" ], path)
        Assert.Equal("uses the console", why)
    | other -> failwithf "The module initializer uses the console: %A" other
