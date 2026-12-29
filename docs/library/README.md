# Library reference

`dotelm docs --out docs/library` made it from the comments in the source of each library. The same is on
the command line: `dotelm docs`, `dotelm docs Dict`, `dotelm docs Dict.get`, `dotelm docs --search TEXT`.

A project can use the packages that its `elm.json` lists. `dotelm install PACKAGE` adds one.

| Module | Package | What it is for |
|---|---|---|
| [Array](Array.md) | elm/core | Lists with quick access to any place. |
| [Basics](Basics.md) | elm/core | Numbers, comparisons, Bool and the operators. Every module has these without an import. |
| [Bitwise](Bitwise.md) | elm/core | Operations on the bits of an Int. |
| [Bytes](Bytes.md) | elm/bytes | Data that is no text, as bytes. |
| [Bytes.Decode](Bytes.Decode.md) | elm/bytes | Reads values out of bytes. |
| [Bytes.Encode](Bytes.Encode.md) | elm/bytes | Writes values as bytes. |
| [Char](Char.md) | elm/core | Letters, digits and other characters. |
| [Checksum](Checksum.md) | dotelm/messages | Numbers that show whether bytes arrived as they were sent. |
| [ChildProcess](ChildProcess.md) | dotelm/child-process | Other programs |
| [Connection](Connection.md) | dotelm/connection | Sends and receives bytes over TCP, for protocols of your own. |
| [Connection.Kept](Connection.Kept.md) | dotelm/connection | Asks a device or server one thing at a time, over a kept TCP connection. |
| [Control](Control.md) | dotelm/control | Runs control logic as a PLC does |
| [Control.Logic](Control.Logic.md) | dotelm/control | The building blocks that a PLC has for its logic, as ordinary functions. |
| [Debug](Debug.md) | elm/core | Shows values while you write a program, and `todo` for what is not written yet. |
| [Derive](Derive.md) | dotelm/derive | What a library sees of a type that says `deriving`. |
| [Dict](Dict.md) | elm/core | A dictionary mapping unique keys to values. |
| [File](File.md) | elm/file | Files that a host lets someone choose. A program's own files are in FileSystem. |
| [File.Download](File.Download.md) | elm/file | Gives a file to whoever uses a host's program. |
| [File.Select](File.Select.md) | elm/file | Asks whoever uses a host's program to choose files. |
| [FileSystem](FileSystem.md) | dotelm/filesystem | Files and folders. |
| [Files](Files.md) | dotelm/filesystem | What programs do with files that is easy to get wrong. |
| [FlatArray](FlatArray.md) | dotelm/flat-array | An array in one block of memory, for programs that change many items one after another |
| [Html](Html.md) | elm/html | The parts of a page: headings, text, lists, tables, forms. |
| [Html.Attributes](Html.Attributes.md) | elm/html | What a part of a page has: a class, a link, a value, a style. |
| [Html.Events](Html.Events.md) | elm/html | The messages that a part of a page gives, such as when someone presses it. |
| [Html.Keyed](Html.Keyed.md) | elm/html | Lists in a page whose items have names, so that they can move. |
| [Html.Lazy](Html.Lazy.md) | elm/html | Parts of a page that are made again only when what they show changes. |
| [Http](Http.md) | elm/http | Send HTTP requests. |
| [Jobs](Jobs.md) | dotelm/control | Several loops and jobs in one program, and what goes between them. |
| [Json](Json.md) | dotelm/json | Writes the functions that read a type from JSON and write it as JSON. |
| [Json.Decode](Json.Decode.md) | elm/json | Reads JSON into values. |
| [Json.Encode](Json.Encode.md) | elm/json | Writes values as JSON. |
| [List](List.md) | elm/core | Lists: map, filter, sort, fold and the like. |
| [Maybe](Maybe.md) | elm/core | A value that may be missing. |
| [Message](Message.md) | dotelm/messages | Reads and writes messages of bytes. |
| [Modbus](Modbus.md) | dotelm/modbus | Reads and writes equipment that speaks Modbus TCP |
| [Parser](Parser.md) | elm/parser | Reads text of any form into values, and says where it is wrong. |
| [Parser.Advanced](Parser.Advanced.md) | elm/parser | The same with your own types for what is wrong and where the parser was. |
| [Platform](Platform.md) | elm/core | Programs without a page, for a host to run. |
| [Platform.Cmd](Platform.Cmd.md) | elm/core | Work that a hosted program asks for. |
| [Platform.Sub](Platform.Sub.md) | elm/core | Events that a hosted program listens to. |
| [Process](Process.md) | elm/core | Waits, and runs tasks beside each other. |
| [Random](Random.md) | elm/random | Random values of any kind. |
| [Regex](Regex.md) | elm/regex | Finds, replaces and splits text with JavaScript's patterns. |
| [Result](Result.md) | elm/core | A value, or what went wrong. |
| [Schema](Schema.md) | dotelm/schema | One description of a type, beside it, that reads the type from JSON and writes it as JSON. |
| [Set](Set.md) | elm/core | A set of unique values. |
| [Settings.Start](Settings.Start.md) | dotelm/settings | What the compiler calls when `main` takes a record. |
| [String](String.md) | elm/core | Text: split, join, convert, trim and the like. |
| [Task](Task.md) | elm/core | Work outside the program that may fail, one after the other. |
| [Terminal](Terminal.md) | dotelm/terminal | Programs on the command line |
| [Time](Time.md) | elm/time | The time now, time zones, days and months. |
| [Tuple](Tuple.md) | elm/core | Pairs of values. |
| [Url](Url.md) | elm/url | Takes a web address apart. |
| [Url.Builder](Url.Builder.md) | elm/url | Makes a web address. |
| [Url.Parser](Url.Parser.md) | elm/url | Turns the path of a web address into a value. |
| [Url.Parser.Query](Url.Parser.Query.md) | elm/url | Reads what comes after the ? of a web address. |
| [VirtualDom](VirtualDom.md) | elm/virtual-dom | What Html is made of. A package of your own may need it. |
| [Web](Web.md) | dotelm/web | A web server: routes, forms, pages and JSON. |
| [Web.Path](Web.Path.md) | dotelm/web | Paths that match requests and make links. |
