using System;
using System.Collections.Generic;
using System.Globalization;
using System.Linq;
using System.Text;

namespace Termacy.Elm.Core;

/// <summary>A JSON value. The fields of an object keep the order they were written in.</summary>
[ElmType("elm/json@1.1.4 Json.Encode.Value")]
public sealed class Json : ElmValue
{
    /// <summary>Null, a bool, long, double, string, <c>Json[]</c> or <see cref="Fields"/>, or else something of the host's.</summary>
    internal readonly object Held;

    Json(object held) => Held = held;

    internal sealed class Fields() : OrderedDictionary<string, Json>(StringComparer.Ordinal);

    public static readonly Json Null = new(null);

    public static Json Of(bool value) => new(value);

    public static Json Of(string value) => new(value ?? throw new ArgumentNullException(nameof(value)));

    public static Json Of(long value) => new(value);

    /// <summary>JSON has one kind of number, so 1.0 is the same as 1.</summary>
    public static Json Of(double value) =>
        Math.Abs(value) <= 9007199254740992 && value == Math.Floor(value) && !(value == 0 && double.IsNegative(value))
            ? new((long)value)
            : new(value);

    public static Json Array(IEnumerable<Json> items) => new(items.ToArray());

    /// <summary>A later field replaces an earlier one of the same name.</summary>
    public static Json Object(IEnumerable<KeyValuePair<string, Json>> fields)
    {
        var made = new Fields();
        foreach (var (name, value) in fields)
            made[name] = value;
        return new(made);
    }

    internal static Json Object(Fields fields) => new(fields);

    /// <summary>Something that only the host understands, such as a file. It is written as <c>{}</c>.</summary>
    public static Json Outside(object value) => new(value);

    /// <summary>Reads JSON text, or throws a <see cref="FormatException"/>.</summary>
    public static Json Parse(string text) => new JsonReader(text).Read();

    static bool Same(double real, long whole) =>
        real >= -9223372036854775808d && real < 9223372036854775808d && real == Math.Floor(real) && (long)real == whole;

    public override bool Same(ElmValue other, Equality work)
    {
        var that = ((Json)other).Held;
        switch (Held)
        {
            case null:
                return that is null;
            case long a:
                return that is long b ? a == b : that is double real && Same(real, a);
            case double a:
                return that is double d ? a == d : that is long whole && Same(a, whole);
            case Json[] items:
                if (that is not Json[] others || items.Length != others.Length)
                    return false;
                for (var index = 0; index < items.Length; index++)
                    if (!work.Add(items[index], others[index]))
                        return false;
                return true;
            case Fields fields:
                if (that is not Fields more || fields.Count != more.Count)
                    return false;
                foreach (var (name, value) in fields)
                    if (!more.TryGetValue(name, out var found) || !work.Add(value, found))
                        return false;
                return true;
            default:
                return Held.Equals(that);
        }
    }

    public override void Show(Display to) => to.Text("<internals>");

    public override string ToString() => Write(0);

    /// <summary>JSON text as JavaScript writes it: on one line, or with each level this much further in, up to 10.</summary>
    public string Write(long indent)
    {
        var margin = (int)Math.Clamp(indent, 0, 10);
        var text = new StringBuilder();
        // A list of what is still to write needs no stack, however deep the value.
        var waiting = new Stack<(object Next, int Depth)>();
        waiting.Push((this, 0));
        var parts = new List<(object, int)>();
        while (waiting.TryPop(out var item))
        {
            if (item.Next is string literal)
            {
                text.Append(literal);
                continue;
            }
            if (item.Next is Name name)
            {
                Quote(text, name.Text);
                text.Append(margin > 0 ? ": " : ":");
                continue;
            }
            var inner = item.Depth + 1;
            string Line(int depth) => margin > 0 ? "\n" + new string(' ', depth * margin) : "";
            switch (((Json)item.Next).Held)
            {
                case null:
                    text.Append("null");
                    break;
                case bool truth:
                    text.Append(truth ? "true" : "false");
                    break;
                case long whole:
                    text.Append(whole.ToString(CultureInfo.InvariantCulture));
                    break;
                case double real:
                    text.Append(double.IsFinite(real) ? Display.Real(real) : "null");
                    break;
                case string written:
                    Quote(text, written);
                    break;
                case Json[] { Length: > 0 } items:
                    for (var index = 0; index < items.Length; index++)
                    {
                        parts.Add(((index == 0 ? "[" : ",") + Line(inner), 0));
                        parts.Add((items[index], inner));
                    }
                    parts.Add((Line(item.Depth) + "]", 0));
                    break;
                case Json[]:
                    text.Append("[]");
                    break;
                case Fields { Count: > 0 } fields:
                    foreach (var (key, value) in fields)
                    {
                        parts.Add(((parts.Count == 0 ? "{" : ",") + Line(inner), 0));
                        parts.Add((new Name(key), 0));
                        parts.Add((value, inner));
                    }
                    parts.Add((Line(item.Depth) + "}", 0));
                    break;
                default:
                    text.Append("{}");
                    break;
            }
            for (var index = parts.Count - 1; index >= 0; index--)
                waiting.Push(parts[index]);
            parts.Clear();
        }
        return text.ToString();
    }

    sealed record Name(string Text);

    static void Quote(StringBuilder to, string text)
    {
        to.Append('"');
        for (var index = 0; index < text.Length; index++)
        {
            var unit = text[index];
            if (char.IsHighSurrogate(unit) && index + 1 < text.Length && char.IsLowSurrogate(text[index + 1]))
                to.Append(unit).Append(text[++index]);
            else if (unit is '"' or '\\')
                to.Append('\\').Append(unit);
            else if (unit >= ' ' && !char.IsSurrogate(unit))
                to.Append(unit);
            else
                to.Append(
                    unit switch
                    {
                        '\n' => "\\n",
                        '\r' => "\\r",
                        '\t' => "\\t",
                        '\b' => "\\b",
                        '\f' => "\\f",
                        _ => "\\u" + ((int)unit).ToString("x4"),
                    }
                );
        }
        to.Append('"');
    }
}

/// <summary>Reads JSON strictly, as JavaScript does, with no limit to how deep it is.</summary>
sealed class JsonReader(string text)
{
    int at;

    sealed class Open
    {
        public List<Json> Items;
        public Json.Fields Fields;
        public string Name;
    }

    FormatException Wrong(string expected) =>
        new(
            $"Expected {expected} at character {at + 1}, but found {(at >= text.Length ? "the end" : $"'{text[at]}'")}."
        );

    void Space()
    {
        while (at < text.Length && text[at] is ' ' or '\t' or '\n' or '\r')
            at++;
    }

    bool Take(char wanted)
    {
        Space();
        if (at >= text.Length || text[at] != wanted)
            return false;
        at++;
        return true;
    }

    public Json Read()
    {
        var open = new Stack<Open>();
        while (true)
        {
            // Something starts here, and may be empty.
            Json value;
            if (Take('['))
            {
                if (!Take(']'))
                {
                    open.Push(new Open { Items = [] });
                    continue;
                }
                value = Json.Array([]);
            }
            else if (Take('{'))
            {
                if (!Take('}'))
                {
                    open.Push(new Open { Fields = [], Name = Key() });
                    continue;
                }
                value = Json.Object(new Json.Fields());
            }
            else
                value = Single();
            // It may end any number of the things around it.
            while (true)
            {
                if (!open.TryPeek(out var around))
                {
                    Space();
                    return at == text.Length ? value : throw Wrong("the end");
                }
                if (around.Items is not null)
                {
                    around.Items.Add(value);
                    if (Take(','))
                        break;
                    if (!Take(']'))
                        throw Wrong("',' or ']'");
                    value = Json.Array(around.Items);
                }
                else
                {
                    around.Fields[around.Name] = value;
                    if (Take(','))
                    {
                        around.Name = Key();
                        break;
                    }
                    if (!Take('}'))
                        throw Wrong("',' or '}'");
                    value = Json.Object(around.Fields);
                }
                open.Pop();
            }
        }
    }

    string Key()
    {
        if (!Take('"'))
            throw Wrong("a field name in double quotes");
        var name = Text();
        return Take(':') ? name : throw Wrong("':'");
    }

    Json Single()
    {
        Space();
        if (at >= text.Length)
            throw Wrong("a value");
        switch (text[at])
        {
            case '"':
                at++;
                return Json.Of(Text());
            case 't' when Word("true"):
                return Json.Of(true);
            case 'f' when Word("false"):
                return Json.Of(false);
            case 'n' when Word("null"):
                return Json.Null;
            case '-' or (>= '0' and <= '9'):
                return Number();
            default:
                throw Wrong("a value");
        }
    }

    bool Word(string word)
    {
        if (string.CompareOrdinal(text, at, word, 0, word.Length) != 0)
            return false;
        at += word.Length;
        return true;
    }

    void Digits()
    {
        if (at >= text.Length || !char.IsAsciiDigit(text[at]))
            throw Wrong("a digit");
        while (at < text.Length && char.IsAsciiDigit(text[at]))
            at++;
    }

    Json Number()
    {
        var start = at;
        if (text[at] == '-')
            at++;
        if (at < text.Length && text[at] == '0')
            at++;
        else
            Digits();
        var whole = true;
        if (at < text.Length && text[at] == '.')
        {
            whole = false;
            at++;
            Digits();
        }
        if (at < text.Length && text[at] is 'e' or 'E')
        {
            whole = false;
            at++;
            if (at < text.Length && text[at] is '+' or '-')
                at++;
            Digits();
        }
        var written = text.AsSpan(start, at - start);
        return
            whole
            && written is not "-0"
            && long.TryParse(written, NumberStyles.AllowLeadingSign, CultureInfo.InvariantCulture, out var number)
            ? Json.Of(number)
            : Json.Of(double.Parse(written, NumberStyles.Float, CultureInfo.InvariantCulture));
    }

    string Text()
    {
        var start = at;
        StringBuilder made = null;
        while (true)
        {
            if (at >= text.Length || text[at] < ' ')
                throw Wrong("'\"'");
            var unit = text[at];
            if (unit == '"')
            {
                var rest = text.AsSpan(start, at - start);
                at++;
                return made is null ? rest.ToString() : made.Append(rest).ToString();
            }
            if (unit != '\\')
            {
                at++;
                continue;
            }
            (made ??= new()).Append(text, start, at - start);
            at++;
            if (at >= text.Length)
                throw Wrong("an escape");
            switch (text[at])
            {
                case '"' or '\\' or '/':
                    made.Append(text[at]);
                    break;
                case 'n':
                    made.Append('\n');
                    break;
                case 'r':
                    made.Append('\r');
                    break;
                case 't':
                    made.Append('\t');
                    break;
                case 'b':
                    made.Append('\b');
                    break;
                case 'f':
                    made.Append('\f');
                    break;
                case 'u':
                    var code = 0;
                    for (var count = 0; count < 4; count++)
                    {
                        at++;
                        if (at >= text.Length || !char.IsAsciiHexDigit(text[at]))
                            throw Wrong("4 hexadecimal digits");
                        code = code * 16 + Convert.ToInt32(text.Substring(at, 1), 16);
                    }
                    made.Append((char)code);
                    break;
                default:
                    throw Wrong("an escape");
            }
            start = ++at;
        }
    }
}

/// <summary>Why a value was not what a decoder wanted. It becomes Elm's own <c>Error</c> only when somebody asks.</summary>
abstract class Problem
{
    public sealed class Field(string name, Problem inner) : Problem
    {
        public string Name => name;
        public Problem Inner => inner;
    }

    public sealed class Index(long index, Problem inner) : Problem
    {
        public long At => index;
        public Problem Inner => inner;
    }

    public sealed class OneOf(List<Problem> all) : Problem
    {
        public List<Problem> All => all;
    }

    public sealed class Failure(string message, Json value) : Problem
    {
        public string Message => message;
        public Json Value => value;
    }
}

readonly record struct Found<A>(A Value, Problem Problem)
{
    public static implicit operator Found<A>(Problem problem) => new(default, problem);
}

/// <summary>Elm's <c>Decoder a</c>.</summary>
[ElmType("elm/json@1.1.4 Json.Decode.Decoder")]
public sealed class Decoder<A> : ElmValue
{
    readonly Func<Json, Found<A>> read;

    internal Decoder(Func<Json, Found<A>> read) => this.read = read;

    internal Found<A> Run(Json value) =>
        System.Runtime.CompilerServices.RuntimeHelpers.TryEnsureSufficientExecutionStack()
            ? read(value)
            : Stack.Continue(read, value, "Json.Decode", 0);

    public override bool Same(ElmValue other, Equality work) => ReferenceEquals(this, other);

    public override void Show(Display to) => to.Text("<internals>");
}

public static class Decoders
{
    static Problem Expecting(string what, Json value) => new Problem.Failure("Expecting " + what, value);

    static Found<A> Good<A>(A value) => new(value, null);

    [Elm("Elm.Kernel.Json.decodeString")]
    public static Decoder<string> String() =>
        new(value => value.Held is string text ? Good(text) : Expecting("a STRING", value));

    [Elm("Elm.Kernel.Json.decodeBool")]
    public static Decoder<bool> Bool() =>
        new(value => value.Held is bool truth ? Good(truth) : Expecting("a BOOL", value));

    /// <summary>A number without a fraction, however it was written. One beyond an <c>Int</c> is not one.</summary>
    [Elm("Elm.Kernel.Json.decodeInt")]
    public static Decoder<long> Int() =>
        new(value =>
            value.Held switch
            {
                long whole => Good(whole),
                double real
                    when real >= -9223372036854775808d && real < 9223372036854775808d && real == Math.Floor(real) =>
                    Good((long)real),
                _ => Expecting("an INT", value),
            }
        );

    [Elm("Elm.Kernel.Json.decodeFloat")]
    public static Decoder<double> Float() =>
        new(value =>
            value.Held switch
            {
                long whole => Good((double)whole),
                double real => Good(real),
                _ => Expecting("a FLOAT", value),
            }
        );

    [Elm("Elm.Kernel.Json.decodeValue")]
    public static Decoder<Json> Value() => new(Good);

    [Elm("Elm.Kernel.Json.decodeNull")]
    public static Decoder<A> Null<A>(A answer) =>
        new(value => value.Held is null ? Good(answer) : Expecting("null", value));

    static Found<ElmList<A>> Items<A>(Decoder<A> decoder, Json[] items)
    {
        var made = new ElmList<A>.Builder();
        for (var index = 0; index < items.Length; index++)
        {
            var found = decoder.Run(items[index]);
            if (found.Problem is not null)
                return new Problem.Index(index, found.Problem);
            made.Add(found.Value);
        }
        return Good(made.Finish());
    }

    [Elm("Elm.Kernel.Json.decodeList")]
    public static Decoder<ElmList<A>> List<A>(Decoder<A> decoder) =>
        new(value => value.Held is Json[] items ? Items(decoder, items) : Expecting("a LIST", value));

    [Elm("Elm.Kernel.Json.decodeArray")]
    public static Decoder<R> Array<A, R>(Fn<ElmList<A>, R> fromList, Decoder<A> decoder) =>
        new(value =>
        {
            if (value.Held is not Json[] items)
                return Expecting("an ARRAY", value);
            var found = Items(decoder, items);
            return found.Problem is null ? Good(fromList.Call(found.Value)) : found.Problem;
        });

    [Elm("Elm.Kernel.Json.decodeKeyValuePairs")]
    public static Decoder<ElmList<ElmTuple<string, A>>> KeyValuePairs<A>(Decoder<A> decoder) =>
        new(value =>
        {
            if (value.Held is not Json.Fields fields)
                return Expecting("an OBJECT", value);
            var made = new ElmList<ElmTuple<string, A>>.Builder();
            foreach (var (name, inner) in fields)
            {
                var found = decoder.Run(inner);
                if (found.Problem is not null)
                    return new Problem.Field(name, found.Problem);
                made.Add(new(name, found.Value));
            }
            return Good(made.Finish());
        });

    [Elm("Elm.Kernel.Json.decodeField")]
    public static Decoder<A> Field<A>(string name, Decoder<A> decoder) =>
        new(value =>
        {
            if (value.Held is not Json.Fields fields || !fields.TryGetValue(name, out var inner))
                return Expecting($"an OBJECT with a field named `{name}`", value);
            var found = decoder.Run(inner);
            return found.Problem is null ? found : new Problem.Field(name, found.Problem);
        });

    [Elm("Elm.Kernel.Json.decodeIndex")]
    public static Decoder<A> Index<A>(long index, Decoder<A> decoder) =>
        new(value =>
        {
            if (value.Held is not Json[] items)
                return Expecting("an ARRAY", value);
            if (index < 0 || index >= items.Length)
                return Expecting($"a LONGER array. Need index {index} but only see {items.Length} entries", value);
            var found = decoder.Run(items[index]);
            return found.Problem is null ? found : new Problem.Index(index, found.Problem);
        });

    [Elm("Elm.Kernel.Json.succeed")]
    public static Decoder<A> Succeed<A>(A answer) => new(_ => Good(answer));

    [Elm("Elm.Kernel.Json.fail")]
    public static Decoder<A> Fail<A>(string message) => new(value => new Problem.Failure(message, value));

    [Elm("Elm.Kernel.Json.andThen")]
    public static Decoder<B> AndThen<A, B>(Fn<A, Decoder<B>> next, Decoder<A> first) =>
        new(value =>
        {
            var found = first.Run(value);
            return found.Problem is null ? next.Call(found.Value).Run(value) : found.Problem;
        });

    [Elm("Elm.Kernel.Json.oneOf")]
    public static Decoder<A> OneOf<A>(ElmList<Decoder<A>> decoders) =>
        new(value =>
        {
            var problems = new List<Problem>();
            for (var at = decoders; !at.IsEmpty; at = at.Tail)
            {
                var found = at.Head.Run(value);
                if (found.Problem is null)
                    return found;
                problems.Add(found.Problem);
            }
            return new Problem.OneOf(problems);
        });

    static Decoder<R> With<A, R>(Decoder<Fn<A, R>> function, Decoder<A> decoder) =>
        new(value =>
        {
            var first = function.Run(value);
            if (first.Problem is not null)
                return first.Problem;
            var found = decoder.Run(value);
            return found.Problem is null ? Good(first.Value.Call(found.Value)) : found.Problem;
        });

    [Elm("Elm.Kernel.Json.map1")]
    public static Decoder<R> Map<A, R>(Fn<A, R> function, Decoder<A> a) =>
        new(value =>
        {
            var found = a.Run(value);
            return found.Problem is null ? Good(function.Call(found.Value)) : found.Problem;
        });

    [Elm("Elm.Kernel.Json.map2")]
    public static Decoder<R> Map<A, B, R>(Fn<A, Fn<B, R>> function, Decoder<A> a, Decoder<B> b) =>
        new(value =>
        {
            var first = a.Run(value);
            if (first.Problem is not null)
                return first.Problem;
            var second = b.Run(value);
            return second.Problem is null ? Good(Apply.Call2(function, first.Value, second.Value)) : second.Problem;
        });

    [Elm("Elm.Kernel.Json.map3")]
    public static Decoder<R> Map<A, B, C, R>(Fn<A, Fn<B, Fn<C, R>>> f, Decoder<A> a, Decoder<B> b, Decoder<C> c) =>
        With(Map(f, a, b), c);

    [Elm("Elm.Kernel.Json.map4")]
    public static Decoder<R> Map<A, B, C, D, R>(
        Fn<A, Fn<B, Fn<C, Fn<D, R>>>> f,
        Decoder<A> a,
        Decoder<B> b,
        Decoder<C> c,
        Decoder<D> d
    ) => With(Map(f, a, b, c), d);

    [Elm("Elm.Kernel.Json.map5")]
    public static Decoder<R> Map<A, B, C, D, E, R>(
        Fn<A, Fn<B, Fn<C, Fn<D, Fn<E, R>>>>> f,
        Decoder<A> a,
        Decoder<B> b,
        Decoder<C> c,
        Decoder<D> d,
        Decoder<E> e
    ) => With(Map(f, a, b, c, d), e);

    [Elm("Elm.Kernel.Json.map6")]
    public static Decoder<R> Map<A, B, C, D, E, F, R>(
        Fn<A, Fn<B, Fn<C, Fn<D, Fn<E, Fn<F, R>>>>>> function,
        Decoder<A> a,
        Decoder<B> b,
        Decoder<C> c,
        Decoder<D> d,
        Decoder<E> e,
        Decoder<F> f
    ) => With(Map(function, a, b, c, d, e), f);

    [Elm("Elm.Kernel.Json.map7")]
    public static Decoder<R> Map<A, B, C, D, E, F, G, R>(
        Fn<A, Fn<B, Fn<C, Fn<D, Fn<E, Fn<F, Fn<G, R>>>>>>> function,
        Decoder<A> a,
        Decoder<B> b,
        Decoder<C> c,
        Decoder<D> d,
        Decoder<E> e,
        Decoder<F> f,
        Decoder<G> g
    ) => With(Map(function, a, b, c, d, e, f), g);

    [Elm("Elm.Kernel.Json.map8")]
    public static Decoder<R> Map<A, B, C, D, E, F, G, H, R>(
        Fn<A, Fn<B, Fn<C, Fn<D, Fn<E, Fn<F, Fn<G, Fn<H, R>>>>>>>> function,
        Decoder<A> a,
        Decoder<B> b,
        Decoder<C> c,
        Decoder<D> d,
        Decoder<E> e,
        Decoder<F> f,
        Decoder<G> g,
        Decoder<H> h
    ) => With(Map(function, a, b, c, d, e, f, g), h);

    /// <summary>Gets the constructors of Elm's <c>Error</c>, whose class only the program has.</summary>
    [Elm("Elm.Kernel.Json.run")]
    public static Result<X, A> Run<X, A>(
        Fn<string, Fn<X, X>> field,
        Fn<long, Fn<X, X>> index,
        Fn<ElmList<X>, X> oneOf,
        Fn<string, Fn<Json, X>> failure,
        Decoder<A> decoder,
        Json value
    )
    {
        var found = decoder.Run(value);
        if (found.Problem is null)
            return new Result<X, A>.Ok(found.Value);
        return new Result<X, A>.Err(Error(found.Problem));

        X Error(Problem problem)
        {
            var path = new Stack<Problem>();
            while (problem is Problem.Field or Problem.Index)
            {
                path.Push(problem);
                problem = problem is Problem.Field named ? named.Inner : ((Problem.Index)problem).Inner;
            }
            var error = problem is Problem.OneOf many
                ? oneOf.Call(ElmList<X>.Of(many.All.Select(Error).ToArray()))
                : Apply.Call2(failure, ((Problem.Failure)problem).Message, ((Problem.Failure)problem).Value);
            while (path.TryPop(out var around))
                error = around is Problem.Field named
                    ? Apply.Call2(field, named.Name, error)
                    : Apply.Call2(index, ((Problem.Index)around).At, error);
            return error;
        }
    }

    [Elm("Elm.Kernel.Json.runOnString")]
    public static Result<X, A> Run<X, A>(
        Fn<string, Fn<X, X>> field,
        Fn<long, Fn<X, X>> index,
        Fn<ElmList<X>, X> oneOf,
        Fn<string, Fn<Json, X>> failure,
        Decoder<A> decoder,
        string text
    )
    {
        Json value;
        try
        {
            value = Json.Parse(text);
        }
        catch (FormatException error)
        {
            return new Result<X, A>.Err(
                Apply.Call2(failure, "This is not valid JSON! " + error.Message, Json.Of(text))
            );
        }
        return Run(field, index, oneOf, failure, decoder, value);
    }
}

/// <summary>An array or object while it is being made. Only the function that started it can see it.</summary>
[ElmType("elm/json@1.1.4 Elm.Kernel.Json.ArrayBuilder")]
public sealed class JsonItems : ElmValue
{
    internal readonly List<Json> Items = [];

    public override bool Same(ElmValue other, Equality work) => ReferenceEquals(this, other);

    public override void Show(Display to) => to.Text("<internals>");
}

[ElmType("elm/json@1.1.4 Elm.Kernel.Json.ObjectBuilder")]
public sealed class JsonFields : ElmValue
{
    internal readonly Json.Fields Fields = [];

    public override bool Same(ElmValue other, Equality work) => ReferenceEquals(this, other);

    public override void Show(Display to) => to.Text("<internals>");
}

public static class Encoders
{
    [Elm("Elm.Kernel.Json.encode")]
    public static string Encode(long indent, Json value) => value.Write(indent);

    [Elm("Elm.Kernel.Json.wrap#string")]
    public static Json String(string value) => Json.Of(value);

    [Elm("Elm.Kernel.Json.wrap#int")]
    public static Json Int(long value) => Json.Of(value);

    [Elm("Elm.Kernel.Json.wrap#float")]
    public static Json Float(double value) => Json.Of(value);

    [Elm("Elm.Kernel.Json.wrap#bool")]
    public static Json Bool(bool value) => Json.Of(value);

    [Elm("Elm.Kernel.Json.encodeNull")]
    public static Json Null() => Json.Null;

    [Elm("Elm.Kernel.Json.emptyArray")]
    public static JsonItems Items(Unit _) => new();

    [Elm("Elm.Kernel.Json.addEntry")]
    public static JsonItems Add<A>(Fn<A, Json> encode, A item, JsonItems to)
    {
        to.Items.Add(encode.Call(item));
        return to;
    }

    [Elm("Elm.Kernel.Json.wrap#array")]
    public static Json Array(JsonItems items) => Json.Array(items.Items);

    [Elm("Elm.Kernel.Json.emptyObject")]
    public static JsonFields Fields(Unit _) => new();

    [Elm("Elm.Kernel.Json.addField")]
    public static JsonFields Add(string name, Json value, JsonFields to)
    {
        to.Fields[name] = value;
        return to;
    }

    [Elm("Elm.Kernel.Json.wrap#object")]
    public static Json Object(JsonFields fields) => Json.Object(fields.Fields);
}
