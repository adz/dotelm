# Elm's packages on .NET

The sources are Elm's own, unchanged. This is where their behaviour is not exactly a browser's.

## elm/json

- An `Int` keeps all its digits, where JavaScript rounds beyond 2^53. A number that does not fit an `Int` is not decoded as one.
- Fields keep the order they were written in. JavaScript puts names that look like numbers first.
- `Json.Decode.field` finds only fields that are in the JSON. JavaScript also finds `length` in a list and `toString` in any object.
- Text that is not JSON gives an error that names the character. Each browser has its own wording, so nothing should depend on it.
- A decoder may go about 10,000 values deep. Beyond that is fault F007.

## elm/bytes

Two `Bytes` are equal when they hold the same bytes. In a browser the comparison says nothing useful.

## elm/file

A host gives an `IFiles`, which asks for files and takes downloads. As in a browser, choosing may never finish, and a download gives no
message. A host can put a file into JSON with `Json.Outside(file)`, which `File.decoder` reads.

## elm/http

A host gives an `IHttp`; `SystemHttp` is the real one.

- There are no cookies unless the `HttpClient` has them, so `riskyRequest` is like `request`. An `IHttp` is told which it was.
- A relative address needs the `HttpClient` to have a `BaseAddress`, and is `BadUrl` otherwise.
- The rules between websites (CORS) are a browser's, and do not apply.
- The boundary of a `multipartBody` is the same every time, so that equal runs send equal requests.

## Ports and flags

A program with ports, or with flags other than `()`, needs a host that knows their types. Ports have no .NET side: a foreign module does
their work with types on both sides. `Program.Run` takes flags from .NET code.
