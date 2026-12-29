using System.Reflection;
using System.Reflection.Metadata;
using System.Reflection.Metadata.Ecma335;

namespace DotElm.Assembling;

/// <summary>What an instruction refers to, with how many values a call takes off the stack and leaves there.</summary>
readonly record struct Operand(int Token, int Takes, int Leaves);

/// <summary>Turns the names in the text into the numbers that instructions and signatures have for them.</summary>
sealed class References
{
    readonly MetadataBuilder rows;
    readonly Outside outside;
    readonly Dictionary<string, Operand> members = [];
    readonly Dictionary<string, Operand> types = [];
    readonly Dictionary<string, Operand>.AlternateLookup<ReadOnlySpan<char>> knownMembers,
        knownTypes;
    readonly Dictionary<string, TypeDefinitionHandle>.AlternateLookup<ReadOnlySpan<char>> ownClasses;
    readonly Dictionary<string, Own>.AlternateLookup<ReadOnlySpan<char>> ownMembers;

    /// <summary>The classes that the program defines, and its members: <c>@7</c>, or <c>Class::name</c>.</summary>
    public Dictionary<string, TypeDefinitionHandle> Classes { get; } = [];
    public Dictionary<string, Own> Members { get; } = [];

    /// <summary>What names such as <c>%7</c> stand for: types given in full only once, and their signatures.</summary>
    readonly Dictionary<string, string>.AlternateLookup<ReadOnlySpan<char>> texts;
    readonly Dictionary<string, byte[]>.AlternateLookup<ReadOnlySpan<char>> signatures;

    public References(MetadataBuilder rows, IReadOnlyList<Assembly> libraries, Dictionary<string, string> texts)
    {
        this.rows = rows;
        this.texts = texts.GetAlternateLookup<ReadOnlySpan<char>>();
        signatures = new Dictionary<string, byte[]>().GetAlternateLookup<ReadOnlySpan<char>>();
        outside = new Outside(rows, libraries);
        knownMembers = members.GetAlternateLookup<ReadOnlySpan<char>>();
        knownTypes = types.GetAlternateLookup<ReadOnlySpan<char>>();
        ownClasses = Classes.GetAlternateLookup<ReadOnlySpan<char>>();
        ownMembers = Members.GetAlternateLookup<ReadOnlySpan<char>>();
    }

    static Type? Basic(ReadOnlySpan<char> name) =>
        name switch
        {
            "int64" => typeof(long),
            "float64" => typeof(double),
            "bool" => typeof(bool),
            "string" => typeof(string),
            "object" => typeof(object),
            "int32" => typeof(int),
            "void" => typeof(void),
            _ => null,
        };

    /// <summary>Where the type ends that starts here.</summary>
    static int End(ReadOnlySpan<char> text, int at)
    {
        for (var depth = 0; at < text.Length; at++)
        {
            var letter = text[at];
            if (letter == '<')
                depth++;
            else if (letter == '>' && depth-- == 0)
                return at;
            else if (letter is ',' or ';' && depth == 0)
                return at;
        }
        return at;
    }

    /// <summary>The types between commas or semicolons.</summary>
    static int Count(ReadOnlySpan<char> text)
    {
        if (text.IsEmpty)
            return 0;
        var count = 1;
        for (var at = End(text, 0); at < text.Length; at = End(text, at + 1))
            count++;
        return count;
    }

    /// <summary>The name of a class, and the types between <c>&lt;</c> and <c>&gt;</c> after it.</summary>
    static void Split(ReadOnlySpan<char> text, out ReadOnlySpan<char> name, out ReadOnlySpan<char> given)
    {
        var open = text.IndexOf('<');
        name = open < 0 ? text : text[..open];
        given = open < 0 ? default : text[(open + 1)..^1];
    }

    public void Encode(BlobBuilder to, ReadOnlySpan<char> text)
    {
        if (text.EndsWith("[]"))
        {
            to.WriteByte(0x1d);
            Encode(to, text[..^2]);
        }
        else if (text[0] == '!')
        {
            var isMethods = text[1] == '!';
            to.WriteByte(isMethods ? (byte)0x1e : (byte)0x13);
            to.WriteCompressedInteger(int.Parse(text[(isMethods ? 2 : 1)..]));
        }
        else if (text[0] == '%')
            to.WriteBytes(Signature(text));
        else if (text is "init")
        {
            // A compiler that does not know this mark may not call the method.
            to.WriteByte(0x1f);
            var mark = Type("System.Runtime.CompilerServices.IsExternalInit");
            to.WriteCompressedInteger(CodedIndex.TypeDefOrRefOrSpec(mark));
            to.WriteByte(Outside.Basic[typeof(void)]);
        }
        else if (Basic(text) is { } basic)
            to.WriteByte(Outside.Basic[basic]);
        else
        {
            Split(text, out var name, out var given);
            if (!given.IsEmpty)
                to.WriteByte(0x15);
            if (ownClasses.TryGetValue(name, out var own))
            {
                to.WriteByte(0x12);
                to.WriteCompressedInteger(CodedIndex.TypeDefOrRefOrSpec(own));
            }
            else
                outside.Class(to, outside.Find(name.ToString(), Count(given)));
            if (!given.IsEmpty)
                All(to, given);
        }
    }

    byte[] Signature(ReadOnlySpan<char> name)
    {
        if (signatures.TryGetValue(name, out var made))
            return made;
        var to = new BlobBuilder();
        Encode(to, texts[name]);
        return signatures[name] = to.ToArray();
    }

    /// <summary>How many types there are, and each of them.</summary>
    public int All(BlobBuilder to, ReadOnlySpan<char> text)
    {
        var count = Count(text);
        to.WriteCompressedInteger(count);
        Each(to, text);
        return count;
    }

    void Each(BlobBuilder to, ReadOnlySpan<char> text)
    {
        for (var at = 0; at < text.Length; )
        {
            var end = End(text, at);
            Encode(to, text[at..end]);
            at = end + 1;
        }
    }

    public BlobHandle Field(ReadOnlySpan<char> type)
    {
        var to = new BlobBuilder();
        to.WriteByte(0x06);
        Encode(to, type);
        return rows.GetOrAddBlob(to);
    }

    public BlobHandle Method(
        bool isStatic,
        int generic,
        ReadOnlySpan<char> takes,
        ReadOnlySpan<char> returns,
        out int count
    )
    {
        var to = new BlobBuilder();
        to.WriteByte((byte)((isStatic ? 0 : 0x20) | (generic > 0 ? 0x10 : 0)));
        if (generic > 0)
            to.WriteCompressedInteger(generic);
        count = Count(takes);
        to.WriteCompressedInteger(count);
        Encode(to, returns);
        Each(to, takes);
        return rows.GetOrAddBlob(to);
    }

    public StandaloneSignatureHandle Locals(ReadOnlySpan<char> types)
    {
        if (types.IsEmpty)
            return default;
        var to = new BlobBuilder();
        to.WriteByte(0x07);
        All(to, types);
        return rows.AddStandaloneSignature(rows.GetOrAddBlob(to));
    }

    public EntityHandle Type(ReadOnlySpan<char> text)
    {
        if (knownTypes.TryGetValue(text, out var known))
            return MetadataTokens.EntityHandle(known.Token);
        EntityHandle made;
        if (Basic(text) is { } basic)
            made = outside.Type(basic);
        else if (text[0] is '!' or '%' || text[^1] is '>' or ']')
        {
            var to = new BlobBuilder();
            Encode(to, text);
            made = rows.AddTypeSpecification(rows.GetOrAddBlob(to));
        }
        else
            made = ownClasses.TryGetValue(text, out var own) ? own : outside.Type(outside.Find(text.ToString(), 0));
        types[text.ToString()] = new Operand(MetadataTokens.GetToken(made), 0, 0);
        return made;
    }

    /// <summary>A member as an operand. <c>newobj</c> names only the class when a program can
    /// call only one constructor of it.</summary>
    public Operand Member(ReadOnlySpan<char> text)
    {
        if (knownMembers.TryGetValue(text, out var known))
            return known;
        var made = Find(text);
        return members[text.ToString()] = made;
    }

    Operand Find(ReadOnlySpan<char> text)
    {
        if (text[0] is '@' or '$')
        {
            Split(text, out var id, out var given);
            var own = Members[id.ToString()];
            return Used(own.Handle, own.Takes, own.Leaves, given);
        }
        var colon = text.IndexOf("::");
        var owner = colon < 0 ? text : text[..colon];
        Split(colon < 0 ? ".ctor" : text[(colon + 2)..], out var name, out var types);
        Split(owner[0] == '%' ? texts[owner] : owner, out var home, out var around);
        if (ownClasses.ContainsKey(home))
        {
            var own = Members[$"{home}::{name}"];
            var handle = around.IsEmpty
                ? own.Handle
                : rows.AddMemberReference(Type(owner), rows.GetOrAddString(name.ToString()), own.Signature);
            return Used(handle, own.Takes, own.Leaves, types);
        }
        var type = Basic(owner) ?? outside.Find(home.ToString(), Count(around));
        var member = outside.Member(type, name.ToString(), Count(types));
        var signature = new BlobBuilder();
        outside.Signature(signature, member);
        var reference = rows.AddMemberReference(
            Type(owner),
            rows.GetOrAddString(member.Name),
            rows.GetOrAddBlob(signature)
        );
        var (takes, leaves) = member switch
        {
            ConstructorInfo made => (made.GetParameters().Length + 1, 0),
            MethodInfo method => (
                method.GetParameters().Length + (method.IsStatic ? 0 : 1),
                method.ReturnType == typeof(void) ? 0 : 1
            ),
            _ => (0, 0),
        };
        return Used(reference, takes, leaves, types);
    }

    Operand Used(EntityHandle handle, int takes, int leaves, ReadOnlySpan<char> given)
    {
        if (!given.IsEmpty)
        {
            var to = new BlobBuilder();
            to.WriteByte(0x0a);
            All(to, given);
            handle = rows.AddMethodSpecification(handle, rows.GetOrAddBlob(to));
        }
        return new Operand(MetadataTokens.GetToken(handle), takes, leaves);
    }
}
