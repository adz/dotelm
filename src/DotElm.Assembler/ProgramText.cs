using System.Reflection.Metadata;

namespace DotElm.Assembling;

/// <summary>A piece of the text.</summary>
readonly record struct Piece(int Start, int Length)
{
    public ReadOnlySpan<char> Of(string text) => text.AsSpan(Start, Length);
}

/// <summary>A type parameter that has to be something, such as a record with a label.</summary>
readonly record struct Need(int Index, Piece Type);

/// <summary>A field or method that the program defines.</summary>
readonly record struct Own(EntityHandle Handle, BlobHandle Signature, int Takes, int Leaves);

sealed class ClassText
{
    public required int Attributes,
        Count;
    public required string Name;
    public Piece Extends;
    public List<Piece> Implements = [];
    public List<Need> Needs = [];
    public List<FieldText> Fields = [];
    public List<MethodText> Methods = [];
    public List<PropertyText> Properties = [];
    public List<(MethodText Own, Piece Other)> Overrides = [];
}

/// <summary>One that can be set has to be, by whoever makes an object.</summary>
readonly record struct PropertyText(string Name, MethodText Get, MethodText? Set);

sealed class FieldText
{
    public required int Attributes;
    public required Piece Type;
    public required string Name;
    public string? Id;
    public Own Own;
}

sealed class MethodText
{
    public required int Attributes,
        Compiled,
        Count;
    public required string Name;
    public Piece Takes,
        Returns,
        Names,
        Locals,
        Code,
        Source;
    public List<Need> Needs = [];
    public string? Id;
    public Own Own;
}

/// <summary>The classes of a program, from the text that Classes.elm writes. The instructions stay text.</summary>
sealed class ProgramText
{
    readonly string text;
    readonly List<ClassText> classes = [];
    readonly Dictionary<string, string> types = [];
    MethodText? method;
    FieldText? field;
    Piece source;
    bool isCode;

    ProgramText(string text) => this.text = text;

    /// <summary>The classes, and by its name in the text each type that is given in full only once.</summary>
    public static (List<ClassText> Classes, Dictionary<string, string> Types) Read(string text)
    {
        var reading = new ProgramText(text);
        for (var start = reading.Types(); start < text.Length; )
        {
            var end = text.IndexOf('\n', start);
            if (end < 0)
                end = text.Length;
            reading.Line(start, end);
            start = end + 1;
        }
        reading.EndCode(text.Length);
        return (reading.classes, reading.types);
    }

    /// <summary>Reads the types, which come first. Gives where they end.</summary>
    int Types()
    {
        var start = 0;
        while (text.AsSpan(start).StartsWith(".type "))
        {
            var end = text.IndexOf('\n', start);
            var name = start + ".type ".Length;
            var space = text.IndexOf(' ', name);
            types.Add(text[name..space], text[(space + 1)..end]);
            start = end + 1;
        }
        return start;
    }

    void EndCode(int at)
    {
        if (isCode)
            method!.Code = new Piece(method.Code.Start, Math.Max(0, at - method.Code.Start));
        isCode = false;
    }

    void Line(int start, int end)
    {
        var line = text.AsSpan(start, end - start);
        if (line[0] != '.' || isCode && (line.StartsWith(".line") || line.StartsWith(".local ")))
            return;
        EndCode(start);
        var space = line.IndexOf(' ');
        var rest = new Piece(start + space + 1, line.Length - space - 1);
        switch (line[..space])
        {
            case ".class":
                Class(new Numbers(rest.Of(text)));
                break;
            case ".field":
                Field(rest);
                break;
            case ".required":
                classes[^1].Properties[^1] = classes[^1].Properties[^1] with { Set = method };
                break;
            case ".method":
                Method(new Numbers(rest.Of(text)));
                break;
            case ".extends":
                classes[^1].Extends = rest;
                break;
            case ".implements":
                classes[^1].Implements.Add(rest);
                break;
            case ".source":
                source = rest;
                break;
            case ".needs":
                Need(rest);
                break;
            case ".id":
                Id(rest.Of(text).ToString());
                break;
            case ".takes":
                method!.Takes = rest;
                break;
            case ".returns":
                method!.Returns = rest;
                break;
            case ".names":
                method!.Names = rest;
                break;
            case ".property":
                classes[^1].Properties.Add(new PropertyText(rest.Of(text).ToString(), method!, null));
                break;
            case ".overrides":
                classes[^1].Overrides.Add((method!, rest));
                break;
            case ".locals":
                Locals(rest, end);
                break;
            default:
                throw new InvalidDataException($"Unexpected in the text of a program: {line}");
        }
    }

    /// <summary>The instructions of the method follow.</summary>
    void Locals(Piece rest, int end)
    {
        method!.Locals = rest;
        method.Code = new Piece(end + 1, 0);
        isCode = true;
    }

    void Need(Piece rest)
    {
        var line = new Numbers(rest.Of(text));
        (method?.Needs ?? classes[^1].Needs).Add(new Need(line.Next(), Remaining(rest, line)));
    }

    void Id(string id)
    {
        if (method is null)
            field!.Id = id;
        else
            method.Id = id;
    }

    /// <summary>What is left of a line after the numbers that were read.</summary>
    static Piece Remaining(Piece line, Numbers read) =>
        new(line.Start + line.Length - read.Rest.Length, read.Rest.Length);

    void Class(Numbers line)
    {
        var (attributes, count) = (line.Next(), line.Next());
        classes.Add(
            new ClassText
            {
                Attributes = attributes,
                Count = count,
                Name = line.Rest.ToString(),
            }
        );
        (method, field) = (null, null);
    }

    void Field(Piece rest)
    {
        var line = new Numbers(rest.Of(text));
        var attributes = line.Next();
        var type = new Piece(Remaining(rest, line).Start, line.Rest.IndexOf(' '));
        var name = line.Rest[(type.Length + 1)..].ToString();
        field = new FieldText
        {
            Attributes = attributes,
            Type = type,
            Name = name,
        };
        classes[^1].Fields.Add(field);
        method = null;
    }

    void Method(Numbers line)
    {
        var (attributes, compiled, count) = (line.Next(), line.Next(), line.Next());
        var name = line.Rest.ToString();
        method = new MethodText
        {
            Attributes = attributes,
            Compiled = compiled,
            Count = count,
            Name = name,
            Source = source,
        };
        classes[^1].Methods.Add(method);
        field = null;
    }
}

/// <summary>Reads the whole numbers at the start of a line, one after another.</summary>
ref struct Numbers(ReadOnlySpan<char> line)
{
    public ReadOnlySpan<char> Rest { get; private set; } = line;

    public int Next()
    {
        var space = Rest.IndexOf(' ');
        var number = int.Parse(space < 0 ? Rest : Rest[..space]);
        Rest = space < 0 ? default : Rest[(space + 1)..];
        return number;
    }
}
