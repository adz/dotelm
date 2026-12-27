using System.Runtime.InteropServices;
using System.Security.Cryptography;
using System.Text;

namespace DotElm.Assembling;

/// <summary>
/// Gives a short number for a function together with all that it can get to in a program. It stays the same as long as
/// all of that does. Lines, the names of parameters, and the numbers that the compiler gave to functions make no
/// difference, so an edit elsewhere in the program does not change it.
/// </summary>
public sealed class Reach
{
    /// <summary>A function, field or class: what it says apart from numbers, and what it refers to.</summary>
    sealed class Part
    {
        public StringBuilder? Words = new();
        public List<string> Names = [];
        public byte[] Says = [];
        public Part[] Uses = [];
    }

    readonly Dictionary<string, Part> parts = [];
    readonly HashSet<string> modules = [];

    /// <summary>Stands for all of the program, where something in it is not understood.</summary>
    readonly Part everything = new();

    public Reach(string text)
    {
        Read(text);
        everything.Says = SHA256.HashData(MemoryMarshal.AsBytes(text.AsSpan()));
        foreach (var part in parts.Values.Distinct())
        {
            part.Uses = part.Names.Select(Find).OfType<Part>().ToArray();
            part.Says = SHA256.HashData(MemoryMarshal.AsBytes(part.Words!.ToString().AsSpan()));
            part.Words = null;
        }
    }

    /// <summary>Of an exposed value of a module, or null when the program has none with this name.</summary>
    public UInt128? From(string module, string name)
    {
        var start = parts.GetValueOrDefault($"{module}::{name}.get") ?? parts.GetValueOrDefault($"{module}::{name}");
        if (start is null)
            return null;
        var numbers = new Dictionary<Part, int>(ReferenceEqualityComparer.Instance) { [start] = 0 };
        var waiting = new Queue<Part>([start]);
        using var hash = IncrementalHash.CreateHash(HashAlgorithmName.SHA256);
        while (waiting.TryDequeue(out var part))
        {
            hash.AppendData(part.Says);
            foreach (var use in part.Uses)
            {
                if (numbers.TryAdd(use, numbers.Count))
                    waiting.Enqueue(use);
                hash.AppendData(BitConverter.GetBytes(numbers[use]));
            }
        }
        return BitConverter.ToUInt128(hash.GetHashAndReset(), 0);
    }

    void Read(string text)
    {
        string module = "",
            source = "";
        // A class of values counts as a whole, because whoever has a value can call all of it.
        var isModule = false;
        var isAfterPlace = false;
        var part = new Part();
        foreach (var range in text.AsSpan().Split('\n'))
        {
            var line = text.AsSpan(range);
            var wasPlace = isAfterPlace;
            isAfterPlace = false;
            if (line.IsEmpty || line.StartsWith(".line ") || line.StartsWith(".local ") || line.StartsWith(".names"))
                continue;
            if (line.StartsWith(".type "))
            {
                var type = line[6..];
                var space = type.IndexOf(' ');
                parts[type[..space].ToString()] = part = new Part();
                Say(part, type[space..]);
            }
            else if (line.StartsWith(".source "))
                source = $"ldstr {line[8..]} ";
            else if (line.StartsWith(".class "))
            {
                module = After(line, 3).ToString();
                isModule = line.StartsWith(Module);
                part = new Part();
                if (isModule)
                    modules.Add(module);
                else
                    parts.Add(module, part);
                Say(part, line);
            }
            else if (isModule && (line.StartsWith(".method ") || line.StartsWith(".field ")))
            {
                var name = After(line, line.StartsWith(".field ") ? 3 : 4);
                part = new Part();
                parts[$"{module}::{name}"] = part;
                if (part != parts.GetValueOrDefault($"{module}::.cctor"))
                    part.Names.Add($"{module}::.cctor");
                Say(part, line[..^name.Length]);
            }
            else if (line.StartsWith(".id "))
                parts[line[4..].ToString()] = part;
            else if (line.StartsWith("ldstr "))
            {
                isAfterPlace = source.Length > 0 && line.StartsWith(source);
                part.Words!.Append(line).Append('\n');
            }
            else if (!(wasPlace && IsPlace(line)))
                Say(part, line);
        }
    }

    /// <summary>A class that only holds the functions of a module: public, abstract and sealed.</summary>
    const string Module = ".class 1048961 ";

    /// <summary>
    /// Whether this is where the code was written, which follows the name of the file. The line is in the highest bits.
    /// </summary>
    static bool IsPlace(ReadOnlySpan<char> line) =>
        line.StartsWith("ldc.i8 ") && long.TryParse(line[7..], out var number) && number >= 1L << 44;

    /// <summary>What comes after this many spaces.</summary>
    static ReadOnlySpan<char> After(ReadOnlySpan<char> line, int spaces)
    {
        for (; spaces > 0; spaces--)
            line = line[(line.IndexOf(' ') + 1)..];
        return line;
    }

    static readonly System.Buffers.SearchValues<char> between = System.Buffers.SearchValues.Create(" <>;,()[]&");

    /// <summary>Adds a line, with a mark in place of each number that the compiler gave.</summary>
    static void Say(Part part, ReadOnlySpan<char> line)
    {
        var words = part.Words!;
        while (!line.IsEmpty)
        {
            var end = line.IndexOfAny(between);
            var word = end < 0 ? line : line[..end];
            if (word.Length > 1 && word[0] is '^' or '@' or '$' or '%' && char.IsAsciiDigit(word[1]))
            {
                words.Append('#').Append(word[1..].TrimStart("0123456789"));
                part.Names.Add(word.ToString());
            }
            else
            {
                words.Append(word);
                if (word.Length > 1 && !char.IsAsciiDigit(word[0]) && word[0] != '!')
                    part.Names.Add(word.ToString());
            }
            if (end < 0)
                break;
            words.Append(line[end]);
            line = line[(end + 1)..];
        }
        words.Append('\n');
    }

    /// <summary>What a word stands for, which is nothing for most.</summary>
    Part? Find(string word)
    {
        if (parts.TryGetValue(word, out var known))
            return known;
        var member = word.IndexOf("::", StringComparison.Ordinal);
        if (member > 0)
            // A module without a class constructor is the usual case.
            return !modules.Contains(word[..member]) ? Find(word[..member])
                : word.EndsWith("::.cctor") ? null
                : everything;
        // A class inside that of a function with type parameters.
        var level = word[0] == '^' ? word.IndexOf('.') : -1;
        return level > 0 ? parts.GetValueOrDefault(word[..level]) : null;
    }
}
