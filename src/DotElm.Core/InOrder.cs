using System;
using System.Collections;
using System.Collections.Generic;

namespace DotElm.Core;

/// <summary>Values by name, in the order that the names came first. .NET has this only since 9.</summary>
class InOrder<T> : IEnumerable<KeyValuePair<string, T>>
{
    // Most have a few names, and to look through those is quicker than to make a table.
    const int Few = 8;

    readonly List<KeyValuePair<string, T>> all = [];
    Dictionary<string, int> places;

    public int Count => all.Count;

    int PlaceOf(string name)
    {
        if (places is not null)
            return places.TryGetValue(name, out var place) ? place : -1;
        for (var index = 0; index < all.Count; index++)
            if (string.Equals(all[index].Key, name))
                return index;
        return -1;
    }

    /// <summary>A name that is there already keeps its place.</summary>
    public T this[string name]
    {
        set
        {
            var item = KeyValuePair.Create(name, value);
            if (PlaceOf(name) is >= 0 and var place)
            {
                all[place] = item;
                return;
            }
            all.Add(item);
            if (places is not null)
                places.Add(name, all.Count - 1);
            else if (all.Count > Few)
                CountPlaces();
        }
    }

    public bool TryGetValue(string name, out T value)
    {
        var place = PlaceOf(name);
        value = place < 0 ? default : all[place].Value;
        return place >= 0;
    }

    public bool Remove(string name, out T value)
    {
        var place = PlaceOf(name);
        value = place < 0 ? default : all[place].Value;
        if (place < 0)
            return false;
        all.RemoveAt(place);
        if (places is not null)
            CountPlaces();
        return true;
    }

    void CountPlaces()
    {
        places = new(StringComparer.Ordinal);
        for (var index = 0; index < all.Count; index++)
            places.Add(all[index].Key, index);
    }

    public List<KeyValuePair<string, T>>.Enumerator GetEnumerator() => all.GetEnumerator();

    IEnumerator<KeyValuePair<string, T>> IEnumerable<KeyValuePair<string, T>>.GetEnumerator() => all.GetEnumerator();

    IEnumerator IEnumerable.GetEnumerator() => all.GetEnumerator();
}
