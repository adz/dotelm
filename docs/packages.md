# Packages

A project can import the modules of the packages that its `elm.json` lists, and no others. To list one:

```bash
dotelm install dotelm/web
```

- **It writes** the package with its version into the `elm.json` of the project in this folder.
- **Nothing is downloaded,** because all packages come with dotelm. [library/README.md](library/README.md) names every
  module with its package.
- **A package for tests,** such as `elm-explorations/test`, goes under `test-dependencies`. Only `checks/` and `tests/`
  should import it.
- **A library of your own** is a folder that `dotelm.json` names ([dotnet.md](dotnet.md)). It needs no line in
  `elm.json`.

Elm's own packages are unchanged. The rest of this page says where they do not behave exactly as in a browser.

## elm/json

`dotelm/json` writes decoders and encoders from a line `deriving Json` in the type: [deriving.md](deriving.md).

- An `Int` keeps all its digits, where JavaScript rounds beyond 2^53. A number that does not fit an `Int` is not decoded
  as one.
- Fields keep the order they were written in. JavaScript puts names that look like numbers first.
- `Json.Decode.field` finds only fields that are in the JSON. JavaScript also finds `length` in a list and `toString` in
  any object.
- Text that is not JSON gives an error that names the character. Each browser has its own wording, so nothing should
  depend on it.
- A decoder may go about 10,000 values deep. Beyond that is fault F007.

## elm/bytes

Two `Bytes` are equal when they hold the same bytes. In a browser the comparison says nothing useful.
`0 / 0` is always written with the same bytes, `7F C0 00 00` as a `float32`.

## elm/parser

- `Parser.int` and `Parser.number` fail on a whole number that does not fit an `Int`, as they do on other text that is
  no number. JavaScript gives a rounded number.
- After `chompUntil` and `chompUntilEndOr` the column is that of the text they stop at, as their documentation says. In
  a browser it is too far to the right by the length of that text.

## elm/regex

Patterns are JavaScript's, and .NET runs them. Letters, spaces, line ends and the numbers of groups are as in
JavaScript, and what JavaScript refuses gives `Nothing`.

- A repeated group that can match no characters, such as `(a|)*`, may match less than in a browser.
- In a repeated group, a group inside it keeps what it matched last. JavaScript forgets it at each round.
- `split` stops where the pattern matches no characters twice in one place. In a browser it never ends.
- Two `Regex` are equal when they have the same pattern and options.
- Programs through C (`--target c`) cannot use this package yet.

## elm/html and elm/virtual-dom

A page is data, and `Debug.toString` shows it as HTML text. Text and values are escaped. As in a browser, a page cannot
hold a script, a handler written as text, or an address that starts one.

- HTML text has no handlers, so what `Html.Events` adds is not in it.
- `value` of a `textarea` becomes the text in it, and `value` of a `select` marks the option.
- A property that is a list, an object or null is left out, because HTML text cannot say it. So is a style that would
  end early and bring another one.
- `backgroundColor` and `background-color` are the same style.
- In the text of a `style` element, a space or `\` goes after a `<` that would start a tag.
- An element or attribute with a name that a browser refuses, such as one with a space, is a fault, as it is there.
- `Html.Lazy` makes its part at once.
- Programs through C (`--target c`) cannot use these packages yet.

## elm/file

A host gives an `IFiles`, which asks for files and takes downloads. As in a browser, choosing may never finish, and a
download gives no message. A host can put a file into JSON with `Json.Outside(file)`, which `File.decoder` reads.

## elm/http

A host gives an `IHttp`; `SystemHttp` is the real one.

- There are no cookies unless the `HttpClient` has them, so `riskyRequest` is like `request`. An `IHttp` is told which
  it was.
- A relative address needs the `HttpClient` to have a `BaseAddress`, and is `BadUrl` otherwise.
- The rules between websites (CORS) are a browser's, and do not apply.
- The boundary of a `multipartBody` is the same every time, so that equal runs send equal requests.

## Ports and flags

A program with ports, or with flags other than `()`, needs a host that knows their types. Ports have no .NET side: a
foreign module does their work with types on both sides. `Program.Run` takes flags from .NET code.
