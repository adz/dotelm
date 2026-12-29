using System;
using System.Runtime.CompilerServices;
using System.Runtime.InteropServices;
using System.Threading;

namespace DotElm.Core;

public static class Lists
{
    [Elm("Elm.Kernel.List.cons")]
    public static ElmList<A> Cons<A>(A head, ElmList<A> tail) => new(head, tail);

    [Elm("Elm.Kernel.List.fromArray")]
    public static ElmList<A> FromArray<A>(JsArray<A> items)
    {
        var list = ElmList<A>.Empty;
        for (var index = items.Items.Length - 1; index >= 0; index--)
            list = new(items.Items[index], list);
        return list;
    }

    [Elm("Elm.Kernel.List.toArray")]
    public static JsArray<A> ToArray<A>(ElmList<A> items) => new(items.ToArray());

    /// <summary>An array item. .NET checks the type of each object put in an array, but not of a struct.</summary>
    struct Slot<A>
    {
        public A Item;
    }

    static Slot<A>[] Slots<A>(ElmList<A> items)
    {
        var slots = new Slot<A>[Length(items)];
        for (var index = 0; index < slots.Length; index++, items = items.Tail)
            slots[index].Item = items.Head;
        return slots;
    }

    /// <summary><c>List.foldl step made (List.reverse items)</c> without the reversed list.</summary>
    /// <remarks>
    /// An array is one object, where a reversed copy is one for each item. Copying them is most of what collecting
    /// garbage costs a program that maps long lists.
    /// </remarks>
    [Elm("Elm.Kernel.List.foldReversed")]
    public static B FoldReversed<A, B>(Fn<A, Fn<B, B>> step, B made, ElmList<A> items)
    {
        var all = Slots(items);
        if (step is Fn2<A, B, B> both)
            for (var index = all.Length - 1; index >= 0; index--)
                made = both.Give(Marks.Shared(all[index].Item), made);
        else
            for (var index = all.Length - 1; index >= 0; index--)
                made = step.Call(all[index].Item).Give(made);
        return made;
    }

    // elm/core's own versions, below, ask what kind of function they were given at every item. For items that are not
    // numbers that costs more than the call. These ask once, and call it for the items in the same order: `map`,
    // `filter` and `foldr` begin with the last.

    [Elm("Elm.Kernel.List.foldl")]
    public static B Foldl<A, B>(Fn<A, Fn<B, B>> step, B made, ElmList<A> items)
    {
        if (step is Fn2<A, B, B> both)
            for (; !items.IsEmpty; items = items.Tail)
                made = both.Give(Marks.Shared(items.Head), made);
        else
            for (; !items.IsEmpty; items = items.Tail)
                made = step.Call(items.Head).Give(made);
        return made;
    }

    /// <summary><c>List.foldl step made (List.range low high)</c> without the list.</summary>
    [Elm("Elm.Kernel.List.foldRange")]
    public static B FoldRange<B>(Fn<long, Fn<B, B>> step, B made, long low, long high)
    {
        if (low > high)
            return made;
        // Counting stops at the last number, as one more may be too large.
        if (step is Fn2<long, B, B> both)
            for (var number = low; ; number++)
            {
                made = both.Give(number, made);
                if (number == high)
                    return made;
            }
        for (var number = low; ; number++)
        {
            made = step.Call(number).Give(made);
            if (number == high)
                return made;
        }
    }

    [Elm("Elm.Kernel.List.map")]
    public static ElmList<B> Map<A, B>(Fn<A, B> function, ElmList<A> items)
    {
        var made = ElmList<B>.Empty;
        var all = Slots(items);
        for (var index = all.Length - 1; index >= 0; index--)
            made = new(function.Call(all[index].Item), made);
        return made;
    }

    [Elm("Elm.Kernel.List.filter")]
    public static ElmList<A> Filter<A>(Fn<A, bool> isGood, ElmList<A> items)
    {
        var made = ElmList<A>.Empty;
        var all = Slots(items);
        for (var index = all.Length - 1; index >= 0; index--)
            if (isGood.Call(all[index].Item))
                made = new(all[index].Item, made);
        return made;
    }

    [Elm("Elm.Kernel.List.length")]
    public static long Length<A>(ElmList<A> items)
    {
        var count = 0L;
        for (; !items.IsEmpty; items = items.Tail)
            count++;
        return count;
    }

    [Elm("Elm.Kernel.List.reverse")]
    public static ElmList<A> Reverse<A>(ElmList<A> items)
    {
        var made = ElmList<A>.Empty;
        for (; !items.IsEmpty; items = items.Tail)
            made = new(items.Head, made);
        return made;
    }

    [Elm("Elm.Kernel.List.map2")]
    public static ElmList<R> Map2<A, B, R>(Fn<A, Fn<B, R>> function, ElmList<A> a, ElmList<B> b)
    {
        var made = new ElmList<R>.Builder();
        for (; !a.IsEmpty && !b.IsEmpty; a = a.Tail, b = b.Tail)
            made.Add(Apply.Call2(function, a.Head, b.Head));
        return made.Finish();
    }

    [Elm("Elm.Kernel.List.map3")]
    public static ElmList<R> Map3<A, B, C, R>(Fn<A, Fn<B, Fn<C, R>>> function, ElmList<A> a, ElmList<B> b, ElmList<C> c)
    {
        var made = new ElmList<R>.Builder();
        for (; !a.IsEmpty && !b.IsEmpty && !c.IsEmpty; a = a.Tail, b = b.Tail, c = c.Tail)
            made.Add(Apply.Call3(function, a.Head, b.Head, c.Head));
        return made.Finish();
    }

    [Elm("Elm.Kernel.List.map4")]
    public static ElmList<R> Map4<A, B, C, D, R>(
        Fn<A, Fn<B, Fn<C, Fn<D, R>>>> function,
        ElmList<A> a,
        ElmList<B> b,
        ElmList<C> c,
        ElmList<D> d
    )
    {
        var made = new ElmList<R>.Builder();
        for (; !a.IsEmpty && !b.IsEmpty && !c.IsEmpty && !d.IsEmpty; a = a.Tail, b = b.Tail, c = c.Tail, d = d.Tail)
            made.Add(Apply.Call4(function, a.Head, b.Head, c.Head, d.Head));
        return made.Finish();
    }

    [Elm("Elm.Kernel.List.map5")]
    public static ElmList<R> Map5<A, B, C, D, E, R>(
        Fn<A, Fn<B, Fn<C, Fn<D, Fn<E, R>>>>> function,
        ElmList<A> a,
        ElmList<B> b,
        ElmList<C> c,
        ElmList<D> d,
        ElmList<E> e
    )
    {
        var made = new ElmList<R>.Builder();
        for (
            ;
            !a.IsEmpty && !b.IsEmpty && !c.IsEmpty && !d.IsEmpty && !e.IsEmpty;
            a = a.Tail, b = b.Tail, c = c.Tail, d = d.Tail, e = e.Tail
        )
            made.Add(Apply.Call5(function, a.Head, b.Head, c.Head, d.Head, e.Head));
        return made.Finish();
    }

    [Elm("Elm.Kernel.List.sortBy")]
    public static ElmList<A> SortBy<A, K>(Fn<A, K> key, ElmList<A> list)
    {
        var items = list.ToArray();
        var keyed = new (K Key, A Item)[items.Length];
        for (var index = 0; index < items.Length; index++)
            keyed[index] = (key.Call(items[index]), items[index]);
        Sort(keyed, (a, b) => Comparison.Order(a.Key, b.Key));
        var made = new ElmList<A>.Builder();
        foreach (var (_, item) in keyed)
            made.Add(item);
        return made.Finish();
    }

    [Elm("Elm.Kernel.List.sortWith")]
    public static ElmList<A> SortWith<A>(Fn<A, Fn<A, Order>> compare, ElmList<A> list)
    {
        var items = list.ToArray();
        Sort(items, (a, b) => Apply.Call2(compare, a, b).Tag - 1);
        return ElmList<A>.Of(items);
    }

    /// <summary>A stable merge sort. It ends whatever the comparison says, which .NET's own sort does not promise.</summary>
    static void Sort<T>(T[] items, Comparison<T> compare)
    {
        var (from, to) = (items, new T[items.Length]);
        for (var width = 1; width < items.Length; width *= 2)
        {
            for (var start = 0; start < items.Length; start += 2 * width)
            {
                var (middle, end) = (Math.Min(start + width, items.Length), Math.Min(start + 2 * width, items.Length));
                var (left, right) = (start, middle);
                for (var at = start; at < end; at++)
                    to[at] =
                        left < middle && (right >= end || compare(from[left], from[right]) <= 0)
                            ? from[left++]
                            : from[right++];
            }
            (from, to) = (to, from);
        }
        if (from != items)
            Array.Copy(from, items, items.Length);
    }
}

/// <summary>Memory with room behind the items of an array. Arrays of different lengths can use the same, as each looks
/// at its own items only. Whoever takes the next place, <c>Used</c>, is the only one that may write there.</summary>
internal sealed class Room<A>(A[] places, int used)
{
    internal readonly A[] Places = places;
    internal int Used = used;
}

/// <summary>An array. Only a program with marks changes one, when nobody else can see it.</summary>
[ElmType("Elm.JsArray.JsArray"), ElmType("Elm.Kernel.List.Array")]
public sealed class JsArray<A> : ElmPart
{
    public static readonly JsArray<A> Empty = new([]);
    readonly A[] places;
    readonly int count;

    /// <summary>Null when nobody else can have the memory of this array, so that it may be written to.</summary>
    internal readonly Room<A> Room;

    internal JsArray(A[] items) => (places, count) = (items, items.Length);

    internal JsArray(Room<A> room, int count) => (places, this.count, Room) = (room.Places, count, room);

    internal Span<A> Items => new(places, 0, count);

    /// <summary>For .NET's methods that take no span. Only the first <see cref="Count"/> are items.</summary>
    internal A[] Places => places;
    internal int Count => count;

    /// <summary>One item. A span would look at the type of the memory each time, which is always that of the
    /// items here.</summary>
    internal ref A this[long index]
    {
        [MethodImpl(MethodImplOptions.AggressiveInlining)]
        get
        {
            if ((ulong)index >= (ulong)count)
                throw new IndexOutOfRangeException();
            return ref Unsafe.Add(ref MemoryMarshal.GetArrayDataReference(places), (nint)index);
        }
    }

    public override bool Same(ElmValue other, Equality work)
    {
        var that = (JsArray<A>)other;
        if (Items.Length != that.Items.Length)
            return false;
        for (var index = 0; index < Items.Length; index++)
            if (!work.Add(Items[index], that.Items[index]))
                return false;
        return true;
    }

    public override void Show(Display to) => to.Text("<internals>");
}

public static class JsArrays
{
    [Elm("Elm.Kernel.JsArray.empty")]
    public static JsArray<A> Empty<A>() => JsArray<A>.Empty;

    [Elm("Elm.Kernel.JsArray.singleton")]
    public static JsArray<A> Singleton<A>(A item) => new([item]);

    [Elm("Elm.Kernel.JsArray.length")]
    public static long Length<A>(JsArray<A> array) => array.Items.Length;

    [Elm("Elm.Kernel.JsArray.initialize")]
    public static JsArray<A> Initialize<A>(long size, long offset, Fn<long, A> function)
    {
        var items = new A[size];
        for (var index = 0; index < items.Length; index++)
            items[index] = function.Call(offset + index);
        return new(items);
    }

    [Elm("Elm.Kernel.JsArray.initializeFromList")]
    public static ElmTuple<JsArray<A>, ElmList<A>> InitializeFromList<A>(long most, ElmList<A> list)
    {
        var items = new A[most];
        var count = 0;
        for (; count < items.Length && !list.IsEmpty; list = list.Tail)
            items[count++] = list.Head;
        if (count < items.Length)
            Array.Resize(ref items, count);
        return new(new(items), list);
    }

    [Elm("Elm.Kernel.JsArray.unsafeGet")]
    public static A Get<A>(long index, JsArray<A> array) => array[index];

    [Elm("Elm.Kernel.JsArray.unsafeSet")]
    public static JsArray<A> Set<A>(long index, A item, JsArray<A> array)
    {
        var items = array.Items.ToArray();
        items[index] = item;
        return new(items);
    }

    /// <summary>For a program with marks: the array itself, changed, when nobody else has it. A copy has the other
    /// items too, so those are marked.</summary>
    [MethodImpl(MethodImplOptions.AggressiveInlining)]
    public static JsArray<A> SetMarked<A>(long index, A item, JsArray<A> array)
    {
        if (!array.Shared && array.Room is null)
        {
            ref var place = ref array[index];
            // A block that was changed where it is, is there already, and writing it again has a cost for .NET.
            if (typeof(A).IsValueType || !ReferenceEquals(place, item))
                place = item;
            return array;
        }
        return CopyMarked(index, item, array);
    }

    [MethodImpl(MethodImplOptions.NoInlining)]
    static JsArray<A> CopyMarked<A>(long index, A item, JsArray<A> array)
    {
        var made = Set(index, item, array);
        for (var at = 0; at < made.Items.Length; at++)
            if (at != index)
                Marks.Shared(made.Items[at]);
        return made;
    }

    /// <summary>For a program with marks: an array with one more item. It uses the same memory when there is room and
    /// no other array took it. Both have the items before it, so those are marked. In an array that was made here, all
    /// but the last are marked already.</summary>
    public static JsArray<A> PushMarked<A>(A item, JsArray<A> array)
    {
        var count = array.Items.Length;
        var room = array.Room;
        // No test can show that these marks are needed, as what `Array.get` gives is marked anyway.
        if (room is not null)
            Marks.Shared(array.Items[count - 1]);
        else
            foreach (var other in array.Items)
                Marks.Shared(other);
        if (
            room is null
            || count == room.Places.Length
            || Interlocked.CompareExchange(ref room.Used, count + 1, count) != count
        )
        {
            var places = new A[Math.Max(4, count * 2)];
            array.Items.CopyTo(places);
            room = new(places, count + 1);
        }
        room.Places[count] = item;
        return new(room, count + 1);
    }

    [Elm("Elm.Kernel.JsArray.push")]
    public static JsArray<A> Push<A>(A item, JsArray<A> array)
    {
        var items = new A[array.Items.Length + 1];
        array.Items.CopyTo(items);
        items[^1] = item;
        return new(items);
    }

    [Elm("Elm.Kernel.JsArray.foldl")]
    public static B FoldLeft<A, B>(Fn<A, Fn<B, B>> function, B state, JsArray<A> array)
    {
        foreach (var item in array.Items)
            state = Apply.Call2(function, item, state);
        return state;
    }

    [Elm("Elm.Kernel.JsArray.foldr")]
    public static B FoldRight<A, B>(Fn<A, Fn<B, B>> function, B state, JsArray<A> array)
    {
        for (var index = array.Items.Length - 1; index >= 0; index--)
            state = Apply.Call2(function, array.Items[index], state);
        return state;
    }

    [Elm("Elm.Kernel.JsArray.map")]
    public static JsArray<B> Map<A, B>(Fn<A, B> function, JsArray<A> array)
    {
        var items = new B[array.Items.Length];
        for (var index = 0; index < items.Length; index++)
            items[index] = function.Call(array.Items[index]);
        return new(items);
    }

    [Elm("Elm.Kernel.JsArray.indexedMap")]
    public static JsArray<B> IndexedMap<A, B>(Fn<long, Fn<A, B>> function, long offset, JsArray<A> array)
    {
        var items = new B[array.Items.Length];
        for (var index = 0; index < items.Length; index++)
            items[index] = Apply.Call2(function, offset + index, array.Items[index]);
        return new(items);
    }

    /// <summary>A position below 0 counts back from the end.</summary>
    [Elm("Elm.Kernel.JsArray.slice")]
    public static JsArray<A> Slice<A>(long from, long to, JsArray<A> array)
    {
        var (start, end) = Strings.Between(from, to, array.Items.Length);
        return start >= end ? JsArray<A>.Empty : new(array.Items[start..end].ToArray());
    }

    /// <summary>Adds items until there are <paramref name="most"/>.</summary>
    [Elm("Elm.Kernel.JsArray.appendN")]
    public static JsArray<A> AppendUpTo<A>(long most, JsArray<A> first, JsArray<A> second)
    {
        var count = (int)Math.Min(Math.Max(0, most - first.Items.Length), second.Items.Length);
        var items = new A[first.Items.Length + count];
        first.Items.CopyTo(items);
        second.Items[..count].CopyTo(items.AsSpan(first.Items.Length));
        return new(items);
    }
}
