using System;
using System.Collections.Generic;
using System.Globalization;
using System.Linq;
using System.Text;
using System.Text.RegularExpressions;

namespace DotElm.Core;

/// <summary>A part of a page, whatever its messages are.</summary>
public abstract class MarkupPart : ElmValue
{
    internal abstract void Write(MarkupWriter to, Selection selection);

    /// <summary>The part itself, without what changes its messages.</summary>
    internal virtual MarkupPart Inside => null;

    public override void Show(Display to) => to.Text(Markup.Write(this));
}

/// <summary>Elm's <c>VirtualDom.Node msg</c>: a part of a page, as data. It is shown as its HTML.</summary>
[ElmType("elm/virtual-dom@1.0.6 VirtualDom.Node")]
public abstract class MarkupNode<M> : MarkupPart;

/// <summary>What a <c>select</c> around an option chose. A browser gets it as a property.</summary>
sealed class Selection(string value)
{
    internal string Value { get; } = value;
}

interface IMarkupText
{
    string Text { get; }
}

sealed class MarkupText<M>(string text) : MarkupNode<M>, IMarkupText
{
    public string Text { get; } = text;

    internal override void Write(MarkupWriter to, Selection selection) => to.Text(Text);

    public override bool Same(ElmValue other, Equality work) => other is MarkupText<M> that && that.Text == Text;
}

sealed class MarkupElement<M>(
    string space,
    string tag,
    ElmList<MarkupAttribute<M>> attributes,
    ElmList<string> keys,
    ElmList<MarkupNode<M>> children
) : MarkupNode<M>
{
    readonly string space = space;
    readonly string tag = tag;
    readonly ElmList<MarkupAttribute<M>> attributes = attributes;
    readonly ElmList<string> keys = keys;
    readonly ElmList<MarkupNode<M>> children = children;

    internal override void Write(MarkupWriter to, Selection selection) =>
        Markup.Element(to, space, tag, attributes.ToArray(), children.ToArray(), selection);

    public override bool Same(ElmValue other, Equality work) =>
        other is MarkupElement<M> that
        && that.tag == tag
        && that.space == space
        && work.Add(attributes, that.attributes)
        && work.Add(keys, that.keys)
        && work.Add(children, that.children);
}

/// <summary>A part whose events give another kind of message.</summary>
sealed class MarkupMapped<A, M>(Fn<A, M> change, MarkupNode<A> inside) : MarkupNode<M>
{
    readonly Fn<A, M> change = change;
    readonly MarkupNode<A> inside = inside;

    internal override MarkupPart Inside => inside;

    internal override void Write(MarkupWriter to, Selection selection) => to.Next(inside, selection);

    public override bool Same(ElmValue other, Equality work) =>
        other is MarkupMapped<A, M> that && ReferenceEquals(that.change, change) && work.Add(inside, that.inside);
}

/// <summary>Writes a page with a list of what is still to do, so that a deep page needs no deep stack.</summary>
sealed class MarkupWriter
{
    readonly Stack<(MarkupPart Part, Selection Selection, string End)> later = new();

    /// <summary>Where a <c>pre</c> or <c>textarea</c> starts. A browser leaves out a line end there.</summary>
    int swallows = -1;

    internal StringBuilder To { get; } = new();

    internal void Next(MarkupPart part, Selection selection) => later.Push((part, selection, null));

    internal void End(string tag) => later.Push((null, null, tag));

    internal void Swallows() => swallows = To.Length;

    internal void Text(string text)
    {
        if (To.Length == swallows && text.StartsWith('\n'))
            To.Append('\n');
        Markup.Escape(text, To);
    }

    internal string Run(MarkupPart part)
    {
        Next(part, null);
        while (later.TryPop(out var next))
            if (next.Part is null)
                To.Append("</").Append(next.End).Append('>');
            else
                next.Part.Write(this, next.Selection);
        return To.ToString();
    }
}

/// <summary>What HTML text says of an element: an attribute, a style, or a property that a browser would set.</summary>
enum FactKind
{
    Attribute,
    Style,
    Property,
    Event,
}

/// <summary>Elm's <c>VirtualDom.Attribute msg</c>.</summary>
[ElmType("elm/virtual-dom@1.0.6 VirtualDom.Attribute")]
public sealed class MarkupAttribute<M> : ElmValue
{
    internal MarkupAttribute(FactKind kind, string name, object value, string space = "")
    {
        (Kind, Name, Value, Space) = (kind, name, value, space);
    }

    internal FactKind Kind { get; }
    internal string Name { get; }

    /// <summary>Text for an attribute or a style, JSON for a property, and Elm's handler for an event.</summary>
    internal object Value { get; }

    internal string Space { get; }

    public override bool Same(ElmValue other, Equality work)
    {
        var that = (MarkupAttribute<M>)other;
        return that.Kind == Kind
            && that.Name == Name
            && that.Space == Space
            && Value switch
            {
                string text => text == (string)that.Value,
                Json json => work.Add(json, (Json)that.Value),
                _ => ReferenceEquals(Value, that.Value),
            };
    }

    public override void Show(Display to) => to.Text("<internals>");
}

/// <summary>What elm/virtual-dom leaves to the world outside, and pages as HTML text.</summary>
public static partial class Markup
{
    [Elm("Elm.Kernel.VirtualDom.text")]
    public static MarkupNode<M> Text<M>(string text) => new MarkupText<M>(text);

    [Elm("Elm.Kernel.VirtualDom.node")]
    public static MarkupNode<M> Node<M>(
        string tag,
        ElmList<MarkupAttribute<M>> attributes,
        ElmList<MarkupNode<M>> children
    ) => Spaced("", tag, attributes, children);

    [Elm("Elm.Kernel.VirtualDom.nodeNS")]
    public static MarkupNode<M> Spaced<M>(
        string space,
        string tag,
        ElmList<MarkupAttribute<M>> attributes,
        ElmList<MarkupNode<M>> children
    ) => new MarkupElement<M>(space, NamedTag(tag), attributes, ElmList<string>.Of([]), children);

    [Elm("Elm.Kernel.VirtualDom.keyedNode")]
    public static MarkupNode<M> Keyed<M>(
        string tag,
        ElmList<MarkupAttribute<M>> attributes,
        ElmList<ElmTuple<string, MarkupNode<M>>> children
    ) => KeyedSpaced("", tag, attributes, children);

    [Elm("Elm.Kernel.VirtualDom.keyedNodeNS")]
    public static MarkupNode<M> KeyedSpaced<M>(
        string space,
        string tag,
        ElmList<MarkupAttribute<M>> attributes,
        ElmList<ElmTuple<string, MarkupNode<M>>> children
    )
    {
        var pairs = children.ToArray();
        return new MarkupElement<M>(
            space,
            NamedTag(tag),
            attributes,
            ElmList<string>.Of([.. pairs.Select(pair => pair.Item0)]),
            ElmList<MarkupNode<M>>.Of([.. pairs.Select(pair => pair.Item1)])
        );
    }

    [Elm("Elm.Kernel.VirtualDom.map")]
    public static MarkupNode<M> Map<A, M>(Fn<A, M> change, MarkupNode<A> inside) =>
        new MarkupMapped<A, M>(change, inside);

    [Elm("Elm.Kernel.VirtualDom.style")]
    public static MarkupAttribute<M> Style<M>(string name, string value) => new(FactKind.Style, name, value);

    [Elm("Elm.Kernel.VirtualDom.property")]
    public static MarkupAttribute<M> Property<M>(string name, Json value) => new(FactKind.Property, Named(name), value);

    [Elm("Elm.Kernel.VirtualDom.attribute")]
    public static MarkupAttribute<M> Attribute<M>(string name, string value) =>
        new(FactKind.Attribute, Named(name), value);

    [Elm("Elm.Kernel.VirtualDom.attributeNS")]
    public static MarkupAttribute<M> SpacedAttribute<M>(string space, string name, string value) =>
        new(FactKind.Attribute, Named(name), value, space);

    /// <summary>HTML text has no handlers, so they are only kept.</summary>
    [Elm("Elm.Kernel.VirtualDom.on")]
    public static MarkupAttribute<M> On<H, M>(Fn<H, long> kind, string name, H handler) =>
        new(FactKind.Event, name, new Handler(kind, handler));

    [Elm("Elm.Kernel.VirtualDom.mapAttribute")]
    public static MarkupAttribute<M> MapAttribute<A, M>(Fn<A, M> change, MarkupAttribute<A> inside) =>
        inside.Kind == FactKind.Event
            ? new(FactKind.Event, inside.Name, new Handler(change, inside.Value))
            : new(inside.Kind, inside.Name, inside.Value, inside.Space);

    /// <summary>A handler with the function that a browser needs to run it.</summary>
    sealed record Handler(object With, object Inside);

    // ---- What may not be in a page, as in Elm: a script, a handler as text, and an address that runs a script.

    [GeneratedRegex("(^|:)script$", RegexOptions.IgnoreCase | RegexOptions.CultureInvariant)]
    private static partial Regex Script();

    [GeneratedRegex("^(on|formAction$)", RegexOptions.IgnoreCase | RegexOptions.CultureInvariant)]
    private static partial Regex OnOrFormAction();

    const string JavaScript = @"j\s*a\s*v\s*a\s*s\s*c\s*r\s*i\s*p\s*t\s*:";

    [GeneratedRegex(@"^[\0-\x20\s]*" + JavaScript, RegexOptions.IgnoreCase | RegexOptions.CultureInvariant)]
    private static partial Regex RunsScript();

    [GeneratedRegex(
        @"^[\0-\x20\s]*(" + JavaScript + @"|d\s*a\s*t\s*a\s*:\s*t\s*e\s*x\s*t\s*\/\s*h\s*t\s*m\s*l\s*(,|;))",
        RegexOptions.IgnoreCase | RegexOptions.CultureInvariant
    )]
    private static partial Regex RunsScriptOrPage();

    [Elm("Elm.Kernel.VirtualDom.noScript")]
    public static string NoScript(string tag) => Script().IsMatch(tag) ? "p" : tag;

    [Elm("Elm.Kernel.VirtualDom.noOnOrFormAction")]
    public static string NoHandler(string name) => OnOrFormAction().IsMatch(name) ? "data-" + name : name;

    [Elm("Elm.Kernel.VirtualDom.noInnerHtmlOrFormAction")]
    public static string NoMarkup(string name) =>
        name is "innerHTML" or "outerHTML" or "formAction" or "__proto__" ? "data-" + name : name;

    [Elm("Elm.Kernel.VirtualDom.noJavaScriptUri")]
    public static string NoScriptAddress(string address) => RunsScript().IsMatch(address) ? "" : address;

    [Elm("Elm.Kernel.VirtualDom.noJavaScriptOrHtmlUri")]
    public static string NoPageAddress(string address) => RunsScriptOrPage().IsMatch(address) ? "" : address;

    [Elm("Elm.Kernel.VirtualDom.noJavaScriptOrHtmlJson")]
    public static Json NoPageValue(Json value) =>
        value.Held switch
        {
            string text when RunsScriptOrPage().IsMatch(text) => Json.Of(""),
            // JavaScript makes text of a list with commas between its items.
            Json[] items when RunsScriptOrPage().IsMatch(Joined(items)) => Json.Of(""),
            _ => value,
        };

    static string Joined(Json[] items) =>
        string.Join(
            ",",
            items.Select(item =>
                item.Held switch
                {
                    string text => text,
                    Json[] more => Joined(more),
                    _ => "",
                }
            )
        );

    // ---- HTML text

    /// <summary>The HTML of a part of a page. Every text and value in it is escaped.</summary>
    public static string Write(MarkupPart part) => new MarkupWriter().Run(part);

    /// <summary>A browser refuses such a name too. In HTML text it could start another attribute or element.</summary>
    static string Named(string name) =>
        name.Length > 0
        && name.All(letter =>
            letter > ' ' && letter != '\x7f' && !"\"'<>/=&".Contains(letter) && !char.IsWhiteSpace(letter)
        )
            ? name
            : throw new ArgumentException($"{name} cannot be the name of an element or an attribute.");

    static string NamedTag(string tag) =>
        tag.Length > 0 && char.IsAsciiLetter(tag[0])
            ? Named(tag)
            : throw new ArgumentException($"{tag} cannot be the name of an element or an attribute.");

    internal static void Escape(string text, StringBuilder to)
    {
        foreach (var letter in text)
            _ = letter switch
            {
                '&' => to.Append("&amp;"),
                '<' => to.Append("&lt;"),
                '>' => to.Append("&gt;"),
                '"' => to.Append("&quot;"),
                '\'' => to.Append("&#39;"),
                _ => to.Append(letter),
            };
    }

    static readonly HashSet<string> WithoutEnd = new(StringComparer.OrdinalIgnoreCase)
    {
        "area",
        "base",
        "br",
        "col",
        "embed",
        "hr",
        "img",
        "input",
        "link",
        "meta",
        "param",
        "source",
        "track",
        "wbr",
    };

    /// <summary>The names of properties in a browser that are not those of the attributes.</summary>
    static string AttributeOf(string property) =>
        property switch
        {
            "className" => "class",
            "htmlFor" => "for",
            "httpEquiv" => "http-equiv",
            "acceptCharset" => "accept-charset",
            "defaultValue" => "value",
            "defaultChecked" => "checked",
            _ => property,
        };

    /// <summary>What a property says as text, or null for one that HTML text cannot say.</summary>
    static string Said(string property, Json value) =>
        value.Held switch
        {
            string text => text,
            long number => number.ToString(CultureInfo.InvariantCulture),
            double number => Strings.FromFloat(number),
            // These two are not on because they are there: they say true or false.
            bool holds when property is "contentEditable" or "spellcheck" => holds ? "true" : "false",
            true => "",
            _ => null,
        };

    /// <summary>The attributes and the styles that these come to.</summary>
    static (OrderedDictionary<string, string> Said, OrderedDictionary<string, string> Styles) Facts<M>(
        MarkupAttribute<M>[] attributes
    )
    {
        var said = new OrderedDictionary<string, string>(StringComparer.Ordinal);
        var styles = new OrderedDictionary<string, string>(StringComparer.Ordinal);
        foreach (var one in attributes)
            switch (one.Kind)
            {
                case FactKind.Style:
                    styles[StyleOf(one.Name)] = (string)one.Value;
                    break;
                case FactKind.Attribute:
                    said[one.Name] = (string)one.Value;
                    break;
                case FactKind.Property:
                    // A browser ignores text as a property that is a handler. As an attribute it would run.
                    var name = NoHandler(AttributeOf(one.Name));
                    var text = Said(one.Name, (Json)one.Value);
                    if (text is null)
                        said.Remove(name);
                    // Elm joins the classes, and of everything else the last one counts.
                    else if (name == "class" && said.TryGetValue(name, out var before))
                        said[name] = before + " " + text;
                    else
                        said[name] = text;
                    break;
            }
        return (said, styles);
    }

    static void Start(
        StringBuilder to,
        string tag,
        OrderedDictionary<string, string> said,
        OrderedDictionary<string, string> styles
    )
    {
        to.Append('<').Append(tag);
        foreach (var (name, value) in said)
        {
            to.Append(' ').Append(name).Append("=\"");
            Escape(value, to);
            to.Append('"');
        }
        var style = string.Concat(
            styles.Where(one => IsOneStyle(one.Key, one.Value)).Select(one => $"{one.Key}:{one.Value};")
        );
        if (style != "")
        {
            to.Append(" style=\"");
            Escape(style, to);
            to.Append('"');
        }
        to.Append('>');
    }

    internal static void Element<M>(
        MarkupWriter writer,
        string space,
        string tag,
        MarkupAttribute<M>[] attributes,
        MarkupNode<M>[] children,
        Selection selection
    )
    {
        var isTag = (string name) => space == "" && tag.Equals(name, StringComparison.OrdinalIgnoreCase);
        var (said, styles) = Facts(attributes);

        // Of these two a browser takes `value` as a property, and HTML text says it inside.
        string content = null;
        if ((isTag("textarea") || isTag("select")) && said.Remove("value", out var chosen))
            if (isTag("select"))
                selection = new(chosen);
            else
                content = chosen;
        if (isTag("option") && selection is not null)
        {
            said.Remove("selected");
            if ((said.TryGetValue("value", out var own) ? own : Words(children)) == selection.Value)
                said["selected"] = "";
        }

        Start(writer.To, tag, said, styles);
        if (space == "" && WithoutEnd.Contains(tag))
            return;
        writer.End(tag);
        if (isTag("textarea") || isTag("pre"))
            writer.Swallows();
        if (content is not null)
            writer.Text(content);
        else if (isTag("style"))
            writer.To.Append(
                NoTags()
                    .Replace(Words(children), found =>
                        (found.Value[1] is '/' or '!' or '?' ? "<\\" : "< ") + found.Value[1]
                    )
            );
        else
            for (var index = children.Length - 1; index >= 0; index--)
                writer.Next(children[index], selection);
    }

    /// <summary>
    /// What starts a tag in the text of a <c>style</c>, which a browser takes as it is and not escaped. In CSS it
    /// stands only in quotes and notes, and a <c>&lt;</c> between sizes keeps its meaning with a space after it.
    /// </summary>
    [GeneratedRegex("<([a-zA-Z/!?])", RegexOptions.CultureInvariant)]
    private static partial Regex NoTags();

    /// <summary>In a browser <c>backgroundColor</c> is another name for <c>background-color</c>.</summary>
    static string StyleOf(string name) =>
        name.StartsWith("--", StringComparison.Ordinal)
            ? name
            : string.Concat(
                name.Select(letter =>
                    char.IsAsciiLetterUpper(letter) ? $"-{char.ToLowerInvariant(letter)}" : $"{letter}"
                )
            );

    static string Words(MarkupPart[] children) =>
        string.Concat(
            children.Select(child =>
            {
                while (child.Inside is { } inside)
                    child = inside;
                return child is IMarkupText text ? text.Text : "";
            })
        );

    /// <summary>
    /// A browser sets each style by itself, so one can never bring another. In HTML text a <c>;</c> could, and so could
    /// brackets or quotes that stay open. Such a style is left out, as a browser does with one it cannot read.
    /// </summary>
    static bool IsOneStyle(string name, string value)
    {
        if (name.Length == 0 || !name.All(letter => char.IsAsciiLetterOrDigit(letter) || letter is '-' or '_'))
            return false;
        var open = new Stack<char>();
        var quote = '\0';
        for (var index = 0; index < value.Length; index++)
        {
            var letter = value[index];
            if (letter == '\\')
            {
                if (++index == value.Length)
                    return false;
            }
            else if (quote != '\0')
            {
                if (letter == '\n')
                    return false;
                if (letter == quote)
                    quote = '\0';
            }
            else if (letter is '"' or '\'')
                quote = letter;
            else if (letter is '(' or '[')
                open.Push(letter == '(' ? ')' : ']');
            else if (letter is ')' or ']')
            {
                if (open.Count == 0 || open.Pop() != letter)
                    return false;
            }
            else if (letter is '{' or '}' || letter == ';' && open.Count == 0)
                return false;
            else if (letter == '/' && index + 1 < value.Length && value[index + 1] == '*')
                return false;
        }
        return quote == '\0' && open.Count == 0;
    }

    // ---- Lazy parts: a server makes each page once, so there is nothing to compare.

    [Elm("Elm.Kernel.VirtualDom.lazy")]
    public static MarkupNode<M> Lazy<A, M>(Fn<A, MarkupNode<M>> view, A a) => view.Call(a);

    [Elm("Elm.Kernel.VirtualDom.lazy2")]
    public static MarkupNode<M> Lazy2<A, B, M>(Fn<A, Fn<B, MarkupNode<M>>> view, A a, B b) => view.Call(a).Call(b);

    [Elm("Elm.Kernel.VirtualDom.lazy3")]
    public static MarkupNode<M> Lazy3<A, B, C, M>(Fn<A, Fn<B, Fn<C, MarkupNode<M>>>> view, A a, B b, C c) =>
        view.Call(a).Call(b).Call(c);

    [Elm("Elm.Kernel.VirtualDom.lazy4")]
    public static MarkupNode<M> Lazy4<A, B, C, D, M>(
        Fn<A, Fn<B, Fn<C, Fn<D, MarkupNode<M>>>>> view,
        A a,
        B b,
        C c,
        D d
    ) => view.Call(a).Call(b).Call(c).Call(d);

    [Elm("Elm.Kernel.VirtualDom.lazy5")]
    public static MarkupNode<M> Lazy5<A, B, C, D, E, M>(
        Fn<A, Fn<B, Fn<C, Fn<D, Fn<E, MarkupNode<M>>>>>> view,
        A a,
        B b,
        C c,
        D d,
        E e
    ) => view.Call(a).Call(b).Call(c).Call(d).Call(e);

    [Elm("Elm.Kernel.VirtualDom.lazy6")]
    public static MarkupNode<M> Lazy6<A, B, C, D, E, F, M>(
        Fn<A, Fn<B, Fn<C, Fn<D, Fn<E, Fn<F, MarkupNode<M>>>>>>> view,
        A a,
        B b,
        C c,
        D d,
        E e,
        F f
    ) => view.Call(a).Call(b).Call(c).Call(d).Call(e).Call(f);

    [Elm("Elm.Kernel.VirtualDom.lazy7")]
    public static MarkupNode<M> Lazy7<A, B, C, D, E, F, G, M>(
        Fn<A, Fn<B, Fn<C, Fn<D, Fn<E, Fn<F, Fn<G, MarkupNode<M>>>>>>>> view,
        A a,
        B b,
        C c,
        D d,
        E e,
        F f,
        G g
    ) => view.Call(a).Call(b).Call(c).Call(d).Call(e).Call(f).Call(g);

    [Elm("Elm.Kernel.VirtualDom.lazy8")]
    public static MarkupNode<M> Lazy8<A, B, C, D, E, F, G, H, M>(
        Fn<A, Fn<B, Fn<C, Fn<D, Fn<E, Fn<F, Fn<G, Fn<H, MarkupNode<M>>>>>>>>> view,
        A a,
        B b,
        C c,
        D d,
        E e,
        F f,
        G g,
        H h
    ) => view.Call(a).Call(b).Call(c).Call(d).Call(e).Call(f).Call(g).Call(h);
}
