# Web.Path

In the package dotelm/web. To use it: `dotelm install dotelm/web`

Paths that both match requests and make links, so that a link always leads somewhere.

    order : Path (Int -> a) a
    order =
        Path.s "orders" |> Path.slash Path.int

    Path.link order 42 == "/orders/42"

A route takes the same path, and its handler gets the number: `Web.get order showOrder`.

## Path

```elm
type Path a b
```

A path that gives its parts to an `a`, and leaves a `b`.

## int

```elm
int : Path (Int -> a) a
```

## link

```elm
link : Path a String -> a
```

The link to a path, once it has all its parts. One that still misses a part is a function, not a `String`.

## match

```elm
match : Path a b -> a -> String -> Maybe b
```

What the parts of a whole path give, if it matches. A slash at the end is part of no path.

## matchLater

```elm
matchLater : Path a b -> (() -> a) -> String -> Maybe (() -> b)
```

The same for a value that is work to get, such as the page that a handler makes. It is worked out only when you call
what comes back, so not at all for a path that does not match.

## rest

```elm
rest : Path (List String -> a) a
```

All segments that are left, also none. `Path.s "files" |> Path.slash Path.rest` matches `/files/src/Main.elm` and
gives `[ "src", "Main.elm" ]`. Nothing can follow it.

A visitor chooses these texts, and `..` can be one of them. Compare them with names that you know before you open a
file.

## s

```elm
s : String -> Path a a
```

One fixed segment.

## slash

```elm
slash : Path b c -> Path a b -> Path a c
```

Adds a second path after the first: `s "customers" |> slash int`.

## string

```elm
string : Path (String -> a) a
```

A segment of any text, except an empty one.

## top

```elm
top : Path a a
```

The path with nothing in it.
