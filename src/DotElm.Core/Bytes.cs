using System;
using System.Buffers.Binary;
using System.Text;

namespace DotElm.Core;

/// <summary>Elm's <c>Bytes</c>. Only an encoder that is still making them changes them.</summary>
[ElmType("elm/bytes@1.0.8 Bytes.Bytes")]
public sealed class Bytes(ReadOnlyMemory<byte> memory) : ElmValue
{
    /// <summary>Where an encoder writes. Null once they are read from somewhere else.</summary>
    internal readonly byte[] Target;

    internal Bytes(byte[] target)
        : this(target.AsMemory()) => Target = target;

    public ReadOnlyMemory<byte> Memory => memory;

    // Elm in a browser finds any two Bytes equal, whatever they hold. That is a bug there, and silent, so it is not copied.
    public override bool Same(ElmValue other, Equality work) => memory.Span.SequenceEqual(((Bytes)other).Memory.Span);

    public override void Show(Display to) => to.Text($"<{memory.Length} bytes>");
}

public static class ByteFunctions
{
    /// <summary>There were not enough bytes, or the decoder gave up.</summary>
    sealed class Ended : Exception;

    [Elm("Elm.Kernel.Bytes.width")]
    public static long Width(Bytes bytes) => bytes.Memory.Length;

    [Elm("Elm.Kernel.Bytes.getHostEndianness")]
    public static Task<X, E> HostEndianness<X, E>(E little, E big) =>
        Work.Now<X, E>(_ => BitConverter.IsLittleEndian ? little : big);

    [Elm("Elm.Kernel.Bytes.encode")]
    public static Bytes Encode<E>(Fn<E, long> width, Fn<E, Fn<Bytes, Fn<long, long>>> write, E encoder)
    {
        var bytes = new Bytes(new byte[width.Call(encoder)]);
        Apply.Call3(write, encoder, bytes, 0);
        return new Bytes(bytes.Memory);
    }

    [Elm("Elm.Kernel.Bytes.decode")]
    public static Maybe<A> Decode<A>(Fn<Bytes, Fn<long, ElmTuple<long, A>>> decoder, Bytes bytes)
    {
        try
        {
            return new Maybe<A>.Just(Apply.Call2(decoder, bytes, 0).Item1);
        }
        catch (Ended)
        {
            return Maybe<A>.Nothing.Value;
        }
    }

    [Elm("Elm.Kernel.Bytes.decodeFailure")]
    public static ElmTuple<long, A> Fail<A>(Bytes bytes, long offset) => throw new Ended();

    // ---- Reading

    static ReadOnlySpan<byte> At(Bytes bytes, long offset, long count) =>
        count >= 0 && offset >= 0 && count <= bytes.Memory.Length - offset
            ? bytes.Memory.Span.Slice((int)offset, (int)count)
            : throw new Ended();

    [Elm("Elm.Kernel.Bytes.read_i8")]
    public static ElmTuple<long, long> Read8(Bytes bytes, long offset) =>
        new(offset + 1, (sbyte)At(bytes, offset, 1)[0]);

    [Elm("Elm.Kernel.Bytes.read_u8")]
    public static ElmTuple<long, long> ReadUnsigned8(Bytes bytes, long offset) =>
        new(offset + 1, At(bytes, offset, 1)[0]);

    [Elm("Elm.Kernel.Bytes.read_i16")]
    public static ElmTuple<long, long> Read16(bool little, Bytes bytes, long offset) =>
        new(
            offset + 2,
            little
                ? BinaryPrimitives.ReadInt16LittleEndian(At(bytes, offset, 2))
                : BinaryPrimitives.ReadInt16BigEndian(At(bytes, offset, 2))
        );

    [Elm("Elm.Kernel.Bytes.read_u16")]
    public static ElmTuple<long, long> ReadUnsigned16(bool little, Bytes bytes, long offset) =>
        new(
            offset + 2,
            little
                ? BinaryPrimitives.ReadUInt16LittleEndian(At(bytes, offset, 2))
                : BinaryPrimitives.ReadUInt16BigEndian(At(bytes, offset, 2))
        );

    [Elm("Elm.Kernel.Bytes.read_i32")]
    public static ElmTuple<long, long> Read32(bool little, Bytes bytes, long offset) =>
        new(
            offset + 4,
            little
                ? BinaryPrimitives.ReadInt32LittleEndian(At(bytes, offset, 4))
                : BinaryPrimitives.ReadInt32BigEndian(At(bytes, offset, 4))
        );

    [Elm("Elm.Kernel.Bytes.read_u32")]
    public static ElmTuple<long, long> ReadUnsigned32(bool little, Bytes bytes, long offset) =>
        new(
            offset + 4,
            little
                ? BinaryPrimitives.ReadUInt32LittleEndian(At(bytes, offset, 4))
                : BinaryPrimitives.ReadUInt32BigEndian(At(bytes, offset, 4))
        );

    [Elm("Elm.Kernel.Bytes.read_f32")]
    public static ElmTuple<long, double> ReadReal32(bool little, Bytes bytes, long offset) =>
        new(
            offset + 4,
            little
                ? BinaryPrimitives.ReadSingleLittleEndian(At(bytes, offset, 4))
                : BinaryPrimitives.ReadSingleBigEndian(At(bytes, offset, 4))
        );

    [Elm("Elm.Kernel.Bytes.read_f64")]
    public static ElmTuple<long, double> ReadReal64(bool little, Bytes bytes, long offset) =>
        new(
            offset + 8,
            little
                ? BinaryPrimitives.ReadDoubleLittleEndian(At(bytes, offset, 8))
                : BinaryPrimitives.ReadDoubleBigEndian(At(bytes, offset, 8))
        );

    [Elm("Elm.Kernel.Bytes.read_bytes")]
    public static ElmTuple<long, Bytes> ReadBytes(long count, Bytes bytes, long offset)
    {
        At(bytes, offset, count);
        return new(offset + count, new Bytes(bytes.Memory.Slice((int)offset, (int)count)));
    }

    /// <summary>UTF-8 without any checks, as Elm reads it: a character that starts before the end is read whole.</summary>
    [Elm("Elm.Kernel.Bytes.read_string")]
    public static ElmTuple<long, string> ReadString(long count, Bytes bytes, long offset)
    {
        if (count > 0)
            At(bytes, offset, count);
        var text = new StringBuilder();
        var end = offset + Math.Max(count, 0);
        int Next() => At(bytes, offset++, 1)[0];
        int More() => Next() & 0x3f;
        while (offset < end)
        {
            var first = Next();
            if (first < 0x80)
                text.Append((char)first);
            else if ((first & 0xe0) == 0xc0)
                text.Append((char)((first & 0x1f) << 6 | More()));
            else if ((first & 0xf0) == 0xe0)
                text.Append((char)((first & 0xf) << 12 | More() << 6 | More()));
            else
            {
                var code = ((first & 7) << 18 | More() << 12 | More() << 6 | More()) - 0x10000;
                text.Append((char)((code >> 10) + 0xd800)).Append((char)(code % 0x400 + 0xdc00));
            }
        }
        return new(offset, text.ToString());
    }

    // ---- Writing. Numbers that are too large lose their upper bits, as in Elm.

    static Span<byte> To(Bytes bytes, long offset) => bytes.Target.AsSpan((int)offset);

    [Elm("Elm.Kernel.Bytes.write_i8"), Elm("Elm.Kernel.Bytes.write_u8")]
    public static long Write8(Bytes bytes, long offset, long number)
    {
        To(bytes, offset)[0] = unchecked((byte)number);
        return offset + 1;
    }

    [Elm("Elm.Kernel.Bytes.write_i16"), Elm("Elm.Kernel.Bytes.write_u16")]
    public static long Write16(Bytes bytes, long offset, long number, bool little)
    {
        if (little)
            BinaryPrimitives.WriteUInt16LittleEndian(To(bytes, offset), unchecked((ushort)number));
        else
            BinaryPrimitives.WriteUInt16BigEndian(To(bytes, offset), unchecked((ushort)number));
        return offset + 2;
    }

    [Elm("Elm.Kernel.Bytes.write_i32"), Elm("Elm.Kernel.Bytes.write_u32")]
    public static long Write32(Bytes bytes, long offset, long number, bool little)
    {
        if (little)
            BinaryPrimitives.WriteUInt32LittleEndian(To(bytes, offset), unchecked((uint)number));
        else
            BinaryPrimitives.WriteUInt32BigEndian(To(bytes, offset), unchecked((uint)number));
        return offset + 4;
    }

    // Processors do not agree on the bits of what is no number, so it always gets the usual ones.
    static readonly float NoNumber32 = BitConverter.UInt32BitsToSingle(0x7FC00000);
    static readonly double NoNumber64 = BitConverter.UInt64BitsToDouble(0x7FF8000000000000);

    [Elm("Elm.Kernel.Bytes.write_f32")]
    public static long WriteReal32(Bytes bytes, long offset, double number, bool little)
    {
        var real = double.IsNaN(number) ? NoNumber32 : (float)number;
        if (little)
            BinaryPrimitives.WriteSingleLittleEndian(To(bytes, offset), real);
        else
            BinaryPrimitives.WriteSingleBigEndian(To(bytes, offset), real);
        return offset + 4;
    }

    [Elm("Elm.Kernel.Bytes.write_f64")]
    public static long WriteReal64(Bytes bytes, long offset, double number, bool little)
    {
        var real = double.IsNaN(number) ? NoNumber64 : number;
        if (little)
            BinaryPrimitives.WriteDoubleLittleEndian(To(bytes, offset), real);
        else
            BinaryPrimitives.WriteDoubleBigEndian(To(bytes, offset), real);
        return offset + 8;
    }

    [Elm("Elm.Kernel.Bytes.write_bytes")]
    public static long WriteBytes(Bytes bytes, long offset, Bytes from)
    {
        from.Memory.Span.CopyTo(To(bytes, offset));
        return offset + from.Memory.Length;
    }

    [Elm("Elm.Kernel.Bytes.getStringWidth")]
    public static long Width(string text) => Encoding.UTF8.GetByteCount(text);

    /// <summary>Half of a pair of surrogates, which is no character, is written as U+FFFD.</summary>
    [Elm("Elm.Kernel.Bytes.write_string")]
    public static long WriteString(Bytes bytes, long offset, string text) =>
        offset + Encoding.UTF8.GetBytes(text, To(bytes, offset));
}
