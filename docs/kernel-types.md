# Trusted package typing inputs

Milestone 3 checks **all bodies** in `vendor/*/src`; it neither reads nor executes JavaScript. Kernel signatures are a small,
reviewable trusted input, not evidence that an implementation has the right ABI. No vendor file is changed.

## Catalog and authority

Task 04e creates versioned data under `library-signatures/`, outside compiler source. Each entry identifies the package,
version and source checksum it authorises, a nominal header or kernel reference, a fully qualified rank-1 scheme, its allowed
owners, and a short source-contract reason. `Bootstrap.load` validates the catalog and the pinned `elm.json` dependency /
exposed-module lists. Local application sources receive no kernel/effect-manager authority. An import of a kernel name never
grants authority by itself. There is no network fallback, wildcard signature, or “unknown kernel has type a”.

Parse signature type syntax using the existing parser in a synthetic ordinary module; elaborate it with the same declaration
rules as source, resolving fully qualified nominal headers. Do **not** infer signatures from the program being checked, or
copy its annotation into the answer during inference. Manifest updates are explicit reviewed data changes. Tests mutate
private fixture copies, never the vendored originals.

Load **nominal headers** first, before source-body checking. They are read from the pinned sources' own `type` declarations;
only types with no Elm source (`carrier` entries and `List`) are written in the catalog. A signature may mention a type declared in an importing
module (for example the encoder type in a signature for byte encoding), or a source-private nominal type. These references
must have matching declared arities, but are not source import edges. Sources still validate their own declarations against
the headers. Trust no ordinary value body from a nominal header.

The core profile has the primitive scope for `Int`, `Float`, `Char`, `String` and `List`, with their canonical identities;
normal module profiles add Elm's default imports. Primitive expression/pattern syntax refers to those identities, not to a
same-spelled user type. The synthetic public `List` type and its pattern constructors are intrinsic; the source operator
`(::)` still resolves through `List`'s infix declaration. Primitive stubs such as `type Int = Int` are recognised only by
catalog identity, never by the shape `type T = T`. Other opaque-looking stubs remain nominal source types for checking.

## Fixed views of kernels

Ordinary primitives have one scheme, e.g. arithmetic is `number -> number -> number`, string length is `String -> Int`, and
scheduler chaining has exactly the variables and nominal result promised by its wrapper. Instantiate these schemes freshly,
including in private helper functions. Retain a stable external-view ID in the typed result.

The original kernel is **not** a simply typed Elm library. The same JavaScript symbol can implement more than one Elm-facing
view. Examples from the sources:

| Kernel spelling | Distinct views needed |
| --- | --- |
| `Elm.Kernel.Platform.batch`, `.map` | command bags and subscription bags are different nominal Elm types |
| `Elm.Kernel.Http.pair` | body builders and multipart parts, with strings, bytes, files or private blob carriers |
| `Elm.Kernel.Http.expect` | message expectations and task resolvers |
| `Elm.Kernel.Json.wrap` | scalar inputs, raw array builders and raw object builders |
| `Elm.Kernel.File.download` | string download and a private safe-byte carrier |

Do not make these falsely universal (`a -> b`), equate the public nominal types, or choose an overload by solving its caller.
Use finite, **preselected** manifest views keyed by package/module, enclosing top-level binding and qualified kernel spelling.
The resolver selects the key before inference. Each key has exactly one scheme. Several keys can share one declared view;
one view ID can later name one boundary adapter. Non-source carriers such as raw JSON arrays/objects and blobs are separate
opaque catalog types, never user-nameable values. `Json.wrap`'s views do not permit arbitrary casts.

For example, the two `batch` owners receive the following distinct schemes (the catalog stores canonical names):

```text
elm/core@<pinned>:Platform.Cmd / batch / Elm.Kernel.Platform.batch
    forall msg. List (Platform.Cmd.Cmd msg) -> Platform.Cmd.Cmd msg
elm/core@<pinned>:Platform.Sub / batch / Elm.Kernel.Platform.batch
    forall msg. List (Platform.Sub.Sub msg) -> Platform.Sub.Sub msg
```

The key is a declaration identity, not an offset or a per-occurrence type override. A modified fixture body must still conform
to the fixed scheme. An unmatched reference is a catalog diagnostic, not permission to invent another view. Inventory every
qualified kernel **AST reference**, including helpers and files such as `Bytes/Encode.elm` and `Bytes/Decode.elm`, which use
kernel qualifications without a source `import Elm.Kernel.Bytes`. This privilege is allowed only for authorised catalog
owners; ordinary qualified imports retain the normal import rules. The AST inventory must equal the set of allowed keys
(no missing keys, unused keys, or comment/string matches). Import-only kernel declarations need no fake value signature.

**Reason:** the dynamically typed kernel uses representation erasure and shared helpers. Rejected: silently skipping kernel
calls, unchecked generic casts, or changing the vendored wrappers to make the checker easier. These scoped signatures are
explicit trust at the existing boundary, not general source-language overloading.

## Legacy effect headers and ports

An authorised `effect module` header gets its implicit values from catalog **slot templates**. A slot maps the header key and
its named local unary type to a fixed nominal output constructor. Thus the current command and subscription slots supply,
respectively, `MyCmd a -> Platform.Cmd.Cmd a` and `MySub a -> Platform.Sub.Sub a`. The compiler substitutes identifiers into
these generic templates; it contains no branch for a particular module, effect type or callback name. Reject unknown slots,
duplicate slots, bad arity and missing/non-local header types. The rest of the module, private manager helpers included,
checks as ordinary Elm. No manager registration, callback execution or implementation is built in milestone 3.

Ports have their Elm 0.19 static checks now, but no runtime: application-only `port module`, a valid incoming/outgoing shape,
and closed serialisable payloads. `ModuleContext.PortRules` supplies `(payload -> msg) -> Sub msg` and
`payload -> Cmd msg` as schemes; `PayloadPolicy` supplies the allowed atomic types and list/array constructors. Unit,
2-/3-tuples and closed records recurse structurally. Unions, functions, open rows and polymorphic payloads are forbidden;
JSON values are an authorised atomic exception. `Maybe a` is a container, as Elm 0.19.1's own `Canonicalize.Effects` has it; `Char` is not an atom. The message
variable is independent of the payload. Bind valid port declarations to symbolic external-view IDs only. The resolver checks
these data-driven rules and the module kind; there is no built-in nominal effect name.

Foreign modules in milestone 5 will provide the same kinds of nominal headers and external schemes through validated library
declarations, plus ABI/effect metadata. The kernel catalog is not a second FFI to expose to applications. Renaming a synthetic
effect type and its catalog entries must leave all checker algorithms unchanged; task 04e tests this with unrelated names.

## Required catalog tests

- Every source module checks with the fixed catalog; exact public schemes are asserted independently for `List.map`,
  `Dict.get`, `Array.indexedMap`, `Bytes.Decode.loop`, `Json.Decode.andThen`, `Random.step`, `Time.every` and `Http.task`.
- Remove a required entry: one catalog error at its kernel reference, no inferred substitute. Add an unused owner key: catalog
  load fails. Change a fixture view's `Int` result to `String`: its wrapper fails with an ordinary type mismatch.
- Swap the two bag views: nominal mismatch. Give a body-view to a multipart part: nominal mismatch. Mutate a trusted helper
  to pass `True` to a byte-reader offset: type mismatch even though it is private.
- Application code cannot import or qualify any kernel, declare an effect manager, or obtain privileges by spoofing a header.
  A local `type Token = Token` stays a normal inhabited union, not a primitive/foreign stub.
