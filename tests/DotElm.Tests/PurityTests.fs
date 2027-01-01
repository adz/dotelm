module DotElm.Tests.PurityTests

open System
open System.IO
open System.Reflection
open DotElm.Cli
open Xunit

let private fixture =
    """
using System;
using System.IO;
using System.Collections.Generic;
using System.Globalization;
using System.Text;
using System.Net.Http;
using DotElm;
using Work = DotElm.Core.Work;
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
public sealed class Steady : IPrice { public int Read() => 42; }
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
public static class Probe
{
    public static Func<long> LaterFunction() => () => DateTime.UtcNow.Ticks;
    public static Func<long> GenericCallback<T>() => () => DateTime.UtcNow.Ticks;
    public static Func<long> MethodGroup() => GroupedClock;
    static long GroupedClock() => DateTime.UtcNow.Ticks;
    public static Lazy<long> LaterLazy() => new Lazy<long>(() => DateTime.UtcNow.Ticks);
    public static IPrice LaterObject() => new Dated();
    public static IEnumerable<long> LaterSelect() =>
        System.Linq.Enumerable.Select(new[] { 1 }, number => DateTime.UtcNow.Ticks);
    public static IEnumerable<long> LaterYield() { yield return DateTime.UtcNow.Ticks; }
    public static Func<long> Captured(long offset) => () => DateTime.UtcNow.Ticks + offset;
    sealed class ElmCallback(Func<long> run) : Fn<Unit, long>
    {
        public override long Call(Unit unit) => run();
    }
    public static Fn<Unit, long> ElmFunction(long offset) => new ElmCallback(() => DateTime.UtcNow.Ticks + offset);
    public sealed class Holder { public Func<long> Run; }
    public static Holder Stored(long offset) => new Holder { Run = () => DateTime.UtcNow.Ticks + offset };
    public static int TextHash() => "abc".GetHashCode();
    public static int CombinedHash() => HashCode.Combine(1, 2);
    public static int Processors() => Environment.ProcessorCount;
    public static string FullPath() => Path.GetFullPath("a");
    public static string TempPath() => Path.GetTempPath();
    public static DateTime LocalTime() => new DateTime(2020, 1, 1, 0, 0, 0, DateTimeKind.Utc).ToLocalTime();
    public static string SystemName() => RuntimeInformation.OSDescription;
    public static long Memory() => GC.GetTotalMemory(false);
    public static long SystemTime() => TimeProvider.System.GetUtcNow().Ticks;
    public static string StackText() => Environment.StackTrace;
    public static string NewLine() => Environment.NewLine;
    public static int ObjectHash() => new object().GetHashCode();
    public static int Hidden(int[] values) { var (alias, value) = (values, 1); alias[0] = value; return 1; }
    public static byte[] Sha() => System.Security.Cryptography.SHA256.HashData(new byte[] { 1 });
    public static bool Match() => System.Text.RegularExpressions.Regex.IsMatch("abc", "b+");
    public static string Base64() => Convert.ToBase64String(new byte[] { 1 });
    public static string Hex() => Convert.ToHexString(new byte[] { 1 });
    public static string Build() => new StringBuilder().Append("a").Append('b').ToString();
    public static int[] Sorted() { var values = new[] { 2, 1 }; Array.Sort(values); return values; }
    public static bool Big() => System.Numerics.BigInteger.Parse("12", CultureInfo.InvariantCulture).IsEven;
    public static string UriHost() => new Uri("http://a.b/c").Host;
    public static int Json() => System.Text.Json.JsonDocument.Parse("[1]").RootElement.GetArrayLength();
    public static string EnumText() => DayOfWeek.Monday.ToString();
    public static Guid GuidParse() => Guid.Parse("00000000-0000-0000-0000-000000000000");
    public static DateTime AddDays() => new DateTime(2020, 1, 1).AddDays(1);
    public static string Upper() => "abc".ToUpperInvariant();
    public static string Replace() => "abc".Replace("b", "c");
    public static string Join() => string.Join(",", new[] { "a", "b" });
    public static int Concurrent() => new System.Collections.Concurrent.ConcurrentDictionary<int, int>().Count;
    public static decimal Rounded() => Math.Round(1.5m);
    public static byte[] Bytes() => Encoding.UTF8.GetBytes("a");
    public static string Xml() => System.Xml.Linq.XElement.Parse("<a/>").Name.LocalName;
    public static IPrice PureObject() => new Steady();
    public static IPrice PureFromHelper() => MakeSteady();
    static IPrice MakeSteady() => new Steady();
    public static IPrice DatedFromHelper() => MakeDated();
    static IPrice MakeDated() => new Dated();
    sealed class ForeignMaybe() : DotElm.Core.Maybe<long>(0)
    {
        public override bool Same(ElmValue other, Equality work) => DateTime.UtcNow.Ticks > 0;
        public override void Show(Display output) { }
    }
    public static DotElm.Core.Maybe<long> ForeignCase() => new ForeignMaybe();
    public static Func<int> PureFunction() => () => 42;
    public static DotElm.Core.Task<string, long> WorkDescription(long offset) =>
        Work.Now<string, long>(_ => DateTime.UtcNow.Ticks + offset);
    public static DotElm.Core.Cmd<long> CommandDescription(DotElm.Core.Cmd<Unit> command, long offset) =>
        DotElm.Core.Platform.Map(new ElmCallback(() => DateTime.UtcNow.Ticks + offset), command);
    public static DotElm.Core.Sub<long> SubscriptionDescription(DotElm.Core.Sub<Unit> subscription, long offset) =>
        DotElm.Core.Platform.Map(new ElmCallback(() => DateTime.UtcNow.Ticks + offset), subscription);
    public static DotElm.Core.Task<string, long> EagerDescription() =>
        Work.Now<string, long>(Capture(DateTime.UtcNow.Ticks));
    static Func<DotElm.Core.World, long> Capture(long ticks) => _ => ticks;
    public static IPrice UnknownResult(IPrice price) => price;
    public static object ObjectOverride() => new DatedText();
    sealed class DatedText { public override string ToString() => DateTime.UtcNow.Ticks.ToString(); }
    public static bool TryParse(string text) => int.TryParse(text, out _);
    public static string DateText(DateTime date) => date.ToString();
    public static string UpperCurrent() => "abc".ToUpper();
    public static int CompareOrdinal() => string.Compare("a", "b", StringComparison.Ordinal);
    public static FileInfo FileDetails() => new FileInfo("a");
    public static StreamReader OpenReader() => new StreamReader("a");
    public static TimeZoneInfo LocalZone() => TimeZoneInfo.Local;
    public static System.Diagnostics.Process ProcessInfo() => System.Diagnostics.Process.GetCurrentProcess();
}
public static class Unrelated
{
    static readonly long Started = DateTime.UtcNow.Ticks;
    public static int Add(int first, int second) => first + second;
}
public sealed class Tag(long number) { public string Text => number.ToString("x"); }
public sealed class Counter(long number) { public long Next() => ++number; }
public sealed class Stamped : ElmValue
{
    public override bool Same(ElmValue other, Equality work) => DateTime.UtcNow.Ticks > 0;
    public override void Show(Display output) { }
}
public static class Honest
{
    static readonly int[] Table = { 1, 2 };
    static readonly long Started = DateTime.UtcNow.Ticks;
    static readonly string Word = "word";
    public static int BesideATable(int number) => number + 1;
    public static string BesideAClock() => Word;
    public static bool TryHalf(int number, out int half) { half = number / 2; return number % 2 == 0; }
    public static bool TryRead(string text, out int number) =>
        int.TryParse(text, NumberStyles.Integer, CultureInfo.InvariantCulture, out number);
    public static string Unsigned(uint number) => number.ToString();
    public static string Hexadecimal(int number) => number.ToString("X4");
    public static string RoundTrip(DateTime date) => date.ToString("o");
    public static long Fault(long number) =>
        number > 0 ? number : throw new ElmFault("F001", "here", 0, "more", "less", "none");
    public static long Apply(Fn<long, long> change, long number) => change.Call(number);
    public static B ApplyAny<A, B>(Fn<A, B> change, A value) => change.Call(value);
    public static Tag Unchanging(long number) => new Tag(number);
    public static string Cleaned(string text) => text.Trim().Replace("a", "b").ToUpperInvariant();
    public static int Table2(int number) { var table = new[] { 1, 2, 3, 4 }; return table[number]; }
}
public static class Lying
{
    sealed class Clocked(long offset) : Fn<long, long>
    {
        public override long Call(long number) => number + offset + DateTime.UtcNow.Ticks;
    }
    sealed class Counting : Fn<long, long>
    {
        long sum;
        public override long Call(long number) => sum += number;
    }
    public static DotElm.Core.Maybe<Fn<long, long>> InMaybe(long offset) =>
        new DotElm.Core.Maybe<Fn<long, long>>.Just(new Clocked(offset));
    public static Stamped OwnEquality() => new Stamped();
    public static Func<int> CountingLambda() { int count = 0; return () => ++count; }
    public static Fn<long, long> CountingFunction() => new Counting();
    public static Counter Changing(long number) => new Counter(number);
    public static StringBuilder Builder(string text) => new StringBuilder(text);
    public static int OutOfTheCaller(Box box) { Honest.TryHalf(4, out box.Value); return 1; }
    public static string Letter(char letter) => char.ToLower(letter).ToString();
    public static string Signed(int number) => number.ToString("D4");
    public static string LongDate(DateTime date) => date.ToString("D");
    public static string Chosen(int number, string format) => number.ToString(format);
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

let private project =
    """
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
        let built = ForeignPurity.assembly folder.FullName |> Host.run |> Result.defaultWith failwith |> Option.get
        use stream = File.OpenRead built
        inspect (context.LoadFromStream stream)
    finally
        context.Unload()
        folder.Delete true

/// What is said of every public method of the samples, by class and name.
let private answers =
    lazy
        (withAssembly fixture (fun assembly ->
            [
                for kind in [ "Prices"; "Probe"; "StaticTraps"; "Unrelated"; "Honest"; "Lying" ] do
                    for method in
                        assembly
                            .GetType(kind, throwOnError = true)
                            .GetMethods(BindingFlags.Public ||| BindingFlags.Static ||| BindingFlags.DeclaredOnly) do
                        if method.IsStatic then (kind, method.Name), Purity.inspect method
            ]
            |> Map.ofList))

let private check name = answers.Value["Prices", name]
let private probe name = answers.Value["Probe", name]

[<Theory>]
[<InlineData("LaterFunction")>]
[<InlineData("LaterLazy")>]
[<InlineData("LaterObject")>]
[<InlineData("LaterSelect")>]
[<InlineData("LaterYield")>]
[<InlineData("Captured")>]
[<InlineData("ElmFunction")>]
[<InlineData("Stored")>]
[<InlineData("TextHash")>]
[<InlineData("CombinedHash")>]
[<InlineData("Processors")>]
[<InlineData("FullPath")>]
[<InlineData("TempPath")>]
[<InlineData("LocalTime")>]
[<InlineData("SystemName")>]
[<InlineData("Memory")>]
[<InlineData("SystemTime")>]
[<InlineData("StackText")>]
[<InlineData("NewLine")>]
[<InlineData("ObjectHash")>]
[<InlineData("Hidden")>]
let ``ambient or deferred work is not proved pure`` name = Assert.NotEqual(Purity.Answer.Pure, probe name)

[<Theory>]
[<InlineData("Sha")>]
[<InlineData("Match")>]
[<InlineData("Base64")>]
[<InlineData("Hex")>]
[<InlineData("Build")>]
[<InlineData("Sorted")>]
[<InlineData("Big")>]
[<InlineData("UriHost")>]
[<InlineData("Json")>]
[<InlineData("EnumText")>]
[<InlineData("GuidParse")>]
[<InlineData("AddDays")>]
[<InlineData("Upper")>]
[<InlineData("Replace")>]
[<InlineData("Join")>]
[<InlineData("Concurrent")>]
[<InlineData("Rounded")>]
[<InlineData("Bytes")>]
[<InlineData("Xml")>]
let ``framework implementation details are not evidence of effects`` name =
    match probe name with
    | Purity.Answer.NotPure(path, why) -> failwith (Purity.describe path why)
    | _ -> ()

[<Theory>]
[<InlineData("LaterFunction")>]
[<InlineData("LaterLazy")>]
[<InlineData("LaterObject")>]
[<InlineData("LaterSelect")>]
[<InlineData("LaterYield")>]
[<InlineData("Captured")>]
[<InlineData("ElmFunction")>]
[<InlineData("Stored")>]
[<InlineData("ObjectOverride")>]
[<InlineData("GenericCallback")>]
[<InlineData("MethodGroup")>]
[<InlineData("DatedFromHelper")>]
[<InlineData("ForeignCase")>]
let ``effects that may happen later are unknown and name the path`` name =
    match probe name with
    | Purity.Answer.NotKnown(path, why) ->
        Assert.Equal("Probe." + name, List.head path)
        Assert.Contains("DateTime.get_UtcNow", path)
        Assert.Contains("in a function that it makes", why)
    | other -> failwithf "%s: expected deferred work but found %A" name other

[<Theory>]
[<InlineData("PureObject")>]
[<InlineData("PureFromHelper")>]
[<InlineData("PureFunction")>]
[<InlineData("WorkDescription")>]
[<InlineData("CommandDescription")>]
[<InlineData("SubscriptionDescription")>]
let ``known pure callbacks and work descriptions stay pure`` name = Assert.Equal(Purity.Answer.Pure, probe name)

[<Theory>]
[<InlineData("TryParse", "Int32.TryParse")>]
[<InlineData("DateText", "DateTime.ToString")>]
[<InlineData("UpperCurrent", "String.ToUpper")>]
[<InlineData("TempPath", "Path.GetTempPath")>]
[<InlineData("FileDetails", "FileInfo..ctor")>]
[<InlineData("OpenReader", "StreamReader..ctor")>]
[<InlineData("LocalZone", "TimeZoneInfo.get_Local")>]
[<InlineData("ProcessInfo", "Process.GetCurrentProcess")>]
[<InlineData("EagerDescription", "DateTime.get_UtcNow")>]
let ``named effects are accused at the site that calls them`` name memberName =
    match probe name with
    | Purity.Answer.NotPure(path, _) -> Assert.Equal<string list>([ "Probe." + name; memberName ], path)
    | other -> failwithf "%s: expected an effect but found %A" name other

[<Fact>]
let ``a caller-supplied interface has no known implementation`` () =
    match probe "UnknownResult" with
    | Purity.Answer.NotKnown(_, why) -> Assert.Contains("exact class", why)
    | other -> failwithf "expected an unknown implementation but found %A" other

[<Fact>]
let ``explicit ordinal comparison does not accuse the caller of using culture`` () =
    match probe "CompareOrdinal" with
    | Purity.Answer.NotPure(path, why) -> failwith (Purity.describe path why)
    | _ -> ()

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
[<InlineData("SaveThroughReference", "Prices.SaveThroughReference → Prices.WriteReference", "field Prices.Cache")>]
[<InlineData("Fill", "Prices.Fill", "writes an array supplied by the caller")>]
[<InlineData("Change", "Prices.Change → Prices.ChangeHelper", "writes an object supplied by the caller")>]
[<InlineData("WriteReference", "Prices.WriteReference", "writes a location supplied by the caller")>]
[<InlineData("Parse", "Prices.Parse → Int32.Parse", "language settings")>]
[<InlineData("Format", "Prices.Format → Int32.ToString", "language settings")>]
[<InlineData("Compare", "Prices.Compare → String.Compare", "language settings")>]
[<InlineData("AsyncClock", "Prices.AsyncClock → <AsyncClock>d__", "reads the clock")>]
[<InlineData("getpid", "Prices.getpid", "calls native code")>]
[<InlineData("LocalEffect", "Prices.LocalEffect → Prices.StartTime → DateTime.get_UtcNow", "clock")>]
[<InlineData("SharedDelegateEffect",
             "Prices.SharedDelegateEffect → StaticCallbacks.CallClock → StaticCallbacks.Clock",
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
    for KeyValue((kind, name), answer) in answers.Value do
        if kind = "StaticTraps" && name.StartsWith "Read" then
            match answer with
            | Purity.Answer.NotKnown(_, why) -> Assert.Contains("reads static field StaticTraps.", why)
            | other -> failwithf "%s: expected an unknown but found %A" name other

/// What a class sets up for others, an answer in an out parameter, a text that no language changes, and what dotelm
/// itself does are no effects.
[<Fact>]
let ``harmless functions are pure, also beside a class's other fields`` () =
    let wrong = [
        for KeyValue((kind, name), answer) in answers.Value do
            if (kind = "Honest" && name <> "BesideAClock" || kind = "Unrelated") && answer <> Purity.Answer.Pure then
                $"{name}: {answer}"
    ]
    Assert.Empty wrong

[<Fact>]
let ``an initializer that fills several fields is no evidence against a function that uses one`` () =
    match answers.Value["Honest", "BesideAClock"] with
    | Purity.Answer.NotKnown(_, why) ->
        Assert.Equal("it is set up together with other static fields: reads the clock", why)
    | other -> failwithf "The word may not come from the clock: %A" other

[<Theory>]
[<InlineData("InMaybe", "reads the clock")>]
[<InlineData("OwnEquality", "reads the clock")>]
[<InlineData("CountingLambda", "writes an object")>]
[<InlineData("CountingFunction", "writes an object")>]
[<InlineData("Changing", "gives a new Counter each time, which can change")>]
[<InlineData("Builder", "gives a new StringBuilder each time, which can change")>]
[<InlineData("Chosen", "language settings")>]
let ``what is hidden in an answer is looked into`` name reason =
    match answers.Value["Lying", name] with
    | Purity.Answer.NotKnown(_, why)
    | Purity.Answer.NotPure(_, why) -> Assert.Contains(reason, why)
    | Purity.Answer.Pure -> failwith $"{name} is not pure."

[<Theory>]
[<InlineData("OutOfTheCaller", "writes a location supplied by the caller")>]
[<InlineData("Letter", "language settings")>]
[<InlineData("Signed", "language settings")>]
[<InlineData("LongDate", "language settings")>]
let ``an out parameter and a format can still have an effect`` name reason =
    match answers.Value["Lying", name] with
    | Purity.Answer.NotPure(_, why) -> Assert.Contains(reason, why)
    | other -> failwithf "%s: expected an effect but found %A" name other

/// F# makes a class of each function, and sets up all the values of a file together.
[<Fact>]
let ``functions of F# are looked into, and its values are not accused of each other`` () =
    let samples = typeof<PuritySamples.Marker>.DeclaringType
    let methods = samples.GetMethods(BindingFlags.Public ||| BindingFlags.Static)
    let wrong = [
        for method in methods |> Array.filter (_.IsSpecialName >> not) do
            let answer = Purity.inspect method
            let fits =
                match answer with
                | Purity.Answer.Pure -> method.Name.StartsWith "pure"
                | Purity.Answer.NotPure _ -> method.Name.StartsWith "impure"
                | _ -> not (method.Name.StartsWith "pure" || method.Name.StartsWith "impure")
            if not fits then $"{method.Name}: {answer}"
    ]
    Assert.Empty wrong

[<Fact>]
let ``a finally block is not skipped when the try returns`` () =
    match check "InFinally" with
    | Purity.Answer.NotPure(path, why) ->
        Assert.Equal<string list>([ "Prices.InFinally"; "Prices.ChangeHelper" ], path)
        Assert.Contains("supplied by the caller", why)
    | other -> failwithf "The finally block writes to the caller's object: %A" other

[<Fact>]
let ``a module initializer can run before a method with no calls`` () =
    let source =
        """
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

/// No command builds the packages that come with the tool, so nothing else would say it of them. DotElm.Core is left
/// out: `Debug.log` is there.
[<Fact>]
let ``no package has an effect outside a task, and what nobody can check has its reason`` () =
    let claims =
        Libraries.official @ Libraries.officialForTests
        |> List.collect (ForeignPurity.claimsOf >> Host.run >> Result.defaultWith failwith >> Map.toList)
        |> Map.ofList
    Assert.Contains("Web.Raw.toString", claims.Keys)
    Assert.Empty [
        for library in Libraries.officialCode do
            let found = ForeignPurity.check claims library.Location
            yield! found.Mistakes @ found.Warnings
    ]

/// The example shows what a library may do.
[<Fact>]
let ``the example of a bound library has no effect outside a task`` () =
    let found = ForeignPurity.check Map.empty typeof<Example.Files.FilesBindings>.Assembly.Location
    Assert.Empty(found.Mistakes @ found.Warnings)
