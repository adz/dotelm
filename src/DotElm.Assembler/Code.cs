using System.Buffers.Binary;
using System.Globalization;
using System.Reflection.Metadata;
using System.Reflection.Metadata.Ecma335;

namespace DotElm.Assembling;

/// <summary>Where the source of the instructions from an offset on is.</summary>
readonly record struct Point(int Offset, int Line, int Column, int LastLine, int LastColumn);

/// <summary>Turns the instructions of one method after another into bytes.</summary>
sealed class Code(MetadataBuilder rows, References references)
{
    byte[] bytes = new byte[4096];
    int length,
        depth,
        deepest;
    readonly List<(int At, int From, int Place)> jumps = [];
    int[] places = new int[64],
        depths = new int[64];
    int highest = -1;

    public List<Point> Points { get; } = [];

    /// <summary>What the source calls some of the locals, by their numbers.</summary>
    public SortedDictionary<int, string> Names { get; } = [];
    public ReadOnlySpan<byte> Bytes => bytes.AsSpan(0, length);
    public int Deepest => deepest;

    public void Write(ReadOnlySpan<char> text)
    {
        (length, depth, deepest) = (0, 0, 0);
        jumps.Clear();
        Points.Clear();
        Names.Clear();
        for (var place = 0; place <= highest; place++)
            (places[place], depths[place]) = (-1, -1);
        highest = -1;
        while (!text.IsEmpty)
        {
            var end = text.IndexOf('\n');
            var line = end < 0 ? text : text[..end];
            text = end < 0 ? default : text[(end + 1)..];
            if (!line.IsEmpty)
                Line(line);
        }
        foreach (var (at, from, place) in jumps)
            BinaryPrimitives.WriteInt32LittleEndian(bytes.AsSpan(at), places[place] - from);
    }

    void Line(ReadOnlySpan<char> line)
    {
        if (char.IsAsciiDigit(line[0]))
        {
            var place = Place(line[..^1]);
            places[place] = length;
            // Nothing falls through to a place after a jump, so what is on the stack is what the jump there left.
            if (depths[place] >= 0)
                depth = depths[place];
            return;
        }
        var space = line.IndexOf(' ');
        var rest = space < 0 ? default : line[(space + 1)..];
        Instruction(space < 0 ? line : line[..space], rest);
    }

    enum Follows
    {
        Nothing,
        Member,
        Type,
        Place,
    }

    /// <summary>The instructions that are always written alike: what follows them, their number, and the change in how
    /// many values are on the stack.</summary>
    static readonly Dictionary<string, (Follows Follows, byte Number, int Change)>.AlternateLookup<
        ReadOnlySpan<char>
    > Alike = new Dictionary<string, (Follows, byte, int)>
    {
        ["ldnull"] = (Follows.Nothing, 0x14, 1),
        ["dup"] = (Follows.Nothing, 0x25, 1),
        ["pop"] = (Follows.Nothing, 0x26, -1),
        ["ldfld"] = (Follows.Member, 0x7b, 0),
        ["stfld"] = (Follows.Member, 0x7d, -2),
        ["ldsfld"] = (Follows.Member, 0x7e, 1),
        ["ldsflda"] = (Follows.Member, 0x7f, 1),
        ["stsfld"] = (Follows.Member, 0x80, -1),
        ["castclass"] = (Follows.Type, 0x74, 0),
        ["isinst"] = (Follows.Type, 0x75, 0),
        ["box"] = (Follows.Type, 0x8c, 0),
        ["newarr"] = (Follows.Type, 0x8d, 0),
        ["stelem"] = (Follows.Type, 0xa4, -3),
        ["ldtoken"] = (Follows.Type, 0xd0, 1),
        ["brfalse"] = (Follows.Place, 0x39, -1),
        ["brtrue"] = (Follows.Place, 0x3a, -1),
        ["beq"] = (Follows.Place, 0x3b, -2),
        ["bne.un"] = (Follows.Place, 0x40, -2),
    }.GetAlternateLookup<ReadOnlySpan<char>>();

    void Instruction(ReadOnlySpan<char> name, ReadOnlySpan<char> rest)
    {
        if (Alike.TryGetValue(name, out var known))
        {
            Add(known.Number, known.Change);
            if (known.Follows == Follows.Member)
                Four(references.Member(rest).Token);
            else if (known.Follows == Follows.Type)
                Four(MetadataTokens.GetToken(references.Type(rest)));
            else if (known.Follows == Follows.Place)
                Target(rest, length + 4);
        }
        else if (!Constant(name, rest) && !Flow(name, rest))
            throw new InvalidDataException($".NET has no such instruction: {name} {rest}");
    }

    /// <summary>Those with a number or text after them.</summary>
    bool Constant(ReadOnlySpan<char> name, ReadOnlySpan<char> rest)
    {
        switch (name)
        {
            case ".line":
                var numbers = new Numbers(rest);
                Points.Add(new Point(length, numbers.Next(), numbers.Next(), numbers.Next(), numbers.Next()));
                return true;
            case ".local":
                var named = new Numbers(rest);
                // One local can stand for a name in each of several branches. A debugger shows the first.
                Names.TryAdd(named.Next(), named.Rest.ToString());
                return true;
            case "ldarg":
                Numbered(0x02, 0x0e, 0x09, int.Parse(rest), 1);
                return true;
            case "ldloc":
                Numbered(0x06, 0x11, 0x0c, int.Parse(rest), 1);
                return true;
            case "stloc":
                Numbered(0x0a, 0x13, 0x0e, int.Parse(rest), -1);
                return true;
            case "starg":
                Numbered(-1, 0x10, 0x0b, int.Parse(rest), -1);
                return true;
            case "ldc.i4":
                Small(int.Parse(rest));
                return true;
            case "ldc.i8":
                Add(0x21, 1);
                Eight(long.Parse(rest));
                return true;
            case "ldc.r8":
                Add(0x23, 1);
                Eight(BitConverter.DoubleToInt64Bits(double.Parse(rest, CultureInfo.InvariantCulture)));
                return true;
            case "ldstr":
                Add(0x72, 1);
                Four(MetadataTokens.GetToken(rows.GetOrAddUserString(Unquoted(rest))));
                return true;
            default:
                return false;
        }
    }

    /// <summary>Those that call, end or choose, and those with a number of two bytes.</summary>
    bool Flow(ReadOnlySpan<char> name, ReadOnlySpan<char> rest)
    {
        switch (name)
        {
            case "call":
                Call(0x28, references.Member(rest));
                return true;
            case "callvirt":
                Call(0x6f, references.Member(rest));
                return true;
            case "newobj":
                var made = references.Member(rest);
                Call(0x73, made with { Takes = made.Takes - 1, Leaves = 1 });
                return true;
            case "ldftn":
                Add(0xfe, 0);
                Add(0x06, 1);
                Four(references.Member(rest).Token);
                return true;
            case "volatile.":
                Add(0xfe, 0);
                Add(0x13, 0);
                return true;
            case "switch":
                Switch(rest);
                return true;
            case "br":
                Add(0x38, 0);
                Target(rest, length + 4);
                break;
            case "ret":
                Add(0x2a, 0);
                break;
            case "throw":
                Add(0x7a, 0);
                break;
            default:
                return false;
        }
        // Nothing goes on after these, so what comes next starts with an empty stack.
        depth = 0;
        return true;
    }

    void Room(int more)
    {
        if (length + more > bytes.Length)
            Array.Resize(ref bytes, Math.Max(bytes.Length * 2, length + more));
    }

    void Add(byte code, int change)
    {
        Room(1);
        bytes[length++] = code;
        depth += change;
        deepest = Math.Max(deepest, depth);
    }

    void Four(int number)
    {
        Room(4);
        BinaryPrimitives.WriteInt32LittleEndian(bytes.AsSpan(length), number);
        length += 4;
    }

    void Eight(long number)
    {
        Room(8);
        BinaryPrimitives.WriteInt64LittleEndian(bytes.AsSpan(length), number);
        length += 8;
    }

    /// <summary>An argument or local. The first four and those below 256 have shorter forms.</summary>
    void Numbered(int first, byte small, byte large, int index, int change)
    {
        if (first >= 0 && index < 4)
            Add((byte)(first + index), change);
        else if (index < 256)
        {
            Add(small, change);
            Add((byte)index, 0);
        }
        else
        {
            Add(0xfe, 0);
            Add(large, change);
            Add((byte)index, 0);
            Add((byte)(index >> 8), 0);
        }
    }

    void Small(int number)
    {
        if (number is >= -1 and <= 8)
            Add((byte)(0x16 + number), 1);
        else if (number is >= -128 and < 128)
        {
            Add(0x1f, 1);
            Add((byte)number, 0);
        }
        else
        {
            Add(0x20, 1);
            Four(number);
        }
    }

    void Call(byte code, Operand called)
    {
        Add(code, -called.Takes);
        Four(called.Token);
        depth += called.Leaves;
        deepest = Math.Max(deepest, depth);
    }

    /// <summary>The number of a place, with room for what is known of it.</summary>
    int Place(ReadOnlySpan<char> digits)
    {
        var place = int.Parse(digits);
        if (place >= places.Length)
        {
            Array.Resize(ref places, place * 2);
            Array.Resize(ref depths, place * 2);
        }
        for (; highest < place; highest++)
            (places[highest + 1], depths[highest + 1]) = (-1, -1);
        return place;
    }

    void Target(ReadOnlySpan<char> name, int from)
    {
        var place = Place(name[1..]);
        depths[place] = depth;
        jumps.Add((length, from, place));
        Four(0);
    }

    void Switch(ReadOnlySpan<char> targets)
    {
        var count = targets.Count('>');
        Add(0x45, -1);
        Four(count);
        var from = length + 4 * count;
        foreach (var range in targets.Split(' '))
            Target(targets[range], from);
    }

    static string Unquoted(ReadOnlySpan<char> text) =>
        text.Contains('\\')
            ? text.ToString().Replace("\\\\", "\0").Replace("\\n", "\n").Replace("\\r", "\r").Replace("\0", "\\")
            : text.ToString();
}
