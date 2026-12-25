using System;
using System.Collections.Generic;

namespace Reference;

// The same jobs as in Programs, but changing data in place, as C# that has to be fast does.
public static class Changing
{
    private sealed class Model
    {
        public long Field0;
        public long Field1;
        public long Field2;
        public long Field3;
        public long Field4;
        public long Field5;
        public long Field6;
        public long Field7;
        public long Field8;
        public long Field9;
        public long Field10;
        public long Field11;
    }

    private static void ApplyUpdate(Model model, long tag, long amount)
    {
        switch (tag)
        {
            case 0:
                model.Field0 = checked(model.Field0 + amount);
                break;
            case 1:
                model.Field1 = checked(model.Field1 + amount);
                break;
            case 2:
                model.Field2 = checked(model.Field2 + amount);
                break;
            case 3:
                model.Field3 = checked(model.Field3 + amount);
                break;
            case 4:
                model.Field4 = checked(model.Field4 + amount);
                break;
            case 5:
                model.Field5 = checked(model.Field5 + amount);
                break;
            case 6:
                model.Field6 = checked(model.Field6 + amount);
                break;
            case 7:
                model.Field7 = checked(model.Field7 + amount);
                break;
            case 8:
                model.Field8 = checked(model.Field8 + amount);
                break;
            case 9:
                model.Field9 = checked(model.Field9 + amount);
                break;
            case 10:
                model.Field10 = checked(model.Field10 + amount);
                break;
            case 11:
                model.Field11 = checked(model.Field11 + amount);
                break;
            case 12:
                model.Field0 = checked(model.Field0 + amount);
                break;
            case 13:
                model.Field1 = checked(model.Field1 + amount);
                break;
            case 14:
                model.Field2 = checked(model.Field2 + amount);
                break;
        }
    }

    public static long RunUpdate()
    {
        var model = new Model();
        for (long n = 0; n != 1000000; n = checked(n + 1))
            ApplyUpdate(model, n % 15, 1);
        return checked(
            model.Field0
            + model.Field1
            + model.Field2
            + model.Field3
            + model.Field4
            + model.Field5
            + model.Field6
            + model.Field7
            + model.Field8
            + model.Field9
            + model.Field10
            + model.Field11
        );
    }

    public static long RunArithmetic()
    {
        long sum = 0;
        for (long n = 1000000; n != 0; n = checked(n - 1))
            sum = checked(sum + checked(n * 17) % 1009);
        return sum;
    }

    private static long Scattered(long n) => n * 7919 % 100003;

    public static long RunList()
    {
        var values = new long[1000000];
        int index = 0;
        for (long n = 1000000; n != 0; n--)
        {
            values[index] = n - 1;
            index++;
        }

        for (int position = 0; position < values.Length; position++)
            values[position] = checked(values[position] + 7);

        int count = 0;
        for (int position = 0; position < values.Length; position++)
        {
            if (values[position] >= 500000)
            {
                values[count] = values[position];
                count++;
            }
        }

        long sum = 0;
        for (int position = 0; position < count; position++)
            sum = checked(sum + values[position]);
        return sum;
    }

    public static long RunDict()
    {
        // Not in order, which Elm's Dict is. The job doesn't need it.
        var found = new Dictionary<long, long>();
        for (long n = 0; n < 100000; n++)
            found[Scattered(n)] = n;
        for (long n = 0; n < 50000; n++)
        {
            long key = Scattered(n);
            if (found.TryGetValue(key, out long old))
                found[key] = old + 1;
        }
        long sum = 0;
        for (long n = 0; n < 100000; n++)
            sum += found.TryGetValue(Scattered(n), out long value) ? value : 0;
        foreach (var item in found)
            sum += item.Key;
        return sum;
    }

    public static long RunDictOfStrings()
    {
        var keys = new List<string>();
        for (long n = 0; n < 30000; n++)
            keys.Add("customer-" + Scattered(n));
        var found = new Dictionary<string, long>(StringComparer.Ordinal);
        foreach (var key in keys)
            found[key] = key.Length;
        long sum = 0;
        foreach (var key in keys)
            sum += found.TryGetValue(key, out long value) ? value : 0;
        return sum;
    }

    private static HashSet<long> BuildSet(long step)
    {
        var found = new HashSet<long>();
        for (long n = 0; n < 50000; n++)
            found.Add(n * step);
        return found;
    }

    public static long RunSet()
    {
        var both = BuildSet(2);
        both.IntersectWith(BuildSet(3));
        var union = BuildSet(2);
        union.UnionWith(BuildSet(3));
        long sum = both.Count + union.Count;
        foreach (var item in both)
            sum += item;
        return sum;
    }

    public static long RunArray()
    {
        var filled = new long[100000];
        for (long n = 0; n < 100000; n++)
            filled[n] = n;
        var changed = (long[])filled.Clone();
        for (long n = 0; n < 100000; n++)
            changed[(int)(Scattered(n) % 100000)] = n;

        long sum = 0;
        for (int index = 0; index < 100000; index++)
            sum += changed[index];

        var mapped = new long[filled.Length];
        for (int index = 0; index < filled.Length; index++)
            mapped[index] = filled[index] + 1;
        foreach (var item in mapped)
            sum += item;
        return sum;
    }

    private sealed class Item
    {
        public long Identifier;
        public string Title;
        public bool Done;
        public long Votes;

        public Item(long identifier, string title, bool done, long votes)
        {
            Identifier = identifier;
            Title = title;
            Done = done;
            Votes = votes;
        }
    }

    public static long RunItems()
    {
        var items = new List<Item>();
        for (long n = 0; n < 200; n++)
            items.Add(new Item(n, "Item " + n, false, 0));

        long sum = 0;
        for (long n = 0; n < 5000; n++)
        {
            long identifier = n % 200;
            foreach (var item in items)
            {
                if (item.Identifier == identifier)
                {
                    item.Votes = item.Votes + 1;
                    item.Done = !item.Done;
                }
            }
            long doneCount = 0;
            foreach (var item in items)
            {
                if (item.Done)
                    doneCount++;
            }
            sum += doneCount;
        }
        return sum;
    }

    public static long RunText()
    {
        var rows = new List<string>();
        for (long n = 0; n < 20000; n++)
            rows.Add(string.Join(",", [n.ToString(), "name " + n, "city".ToUpperInvariant()]));
        var text = string.Join("\n", rows);

        long sum = 0;
        foreach (var line in text.Split('\n'))
        {
            int comma = line.IndexOf(',');
            if (long.TryParse(line.AsSpan(0, comma), out var number))
                sum += number;
        }

        long digitCount = 0;
        foreach (char character in text)
        {
            if (char.IsAsciiDigit(character))
                digitCount++;
        }
        return sum + digitCount;
    }
}
