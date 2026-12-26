# Library reference

`dotelm docs --out docs/library` made it from the comments in the source of each library. The same is on
the command line: `dotelm docs`, `dotelm docs Dict`, `dotelm docs Dict.get`, `dotelm docs --search TEXT`.

| Module | What it is for |
|---|---|
| [Array](Array.md) | Lists with quick access to any place. |
| [Basics](Basics.md) | Numbers, comparisons, Bool and the operators. Every module has these without an import. |
| [Bitwise](Bitwise.md) | Operations on the bits of an Int. |
| [Bytes](Bytes.md) | Data that is no text, as bytes. |
| [Bytes.Decode](Bytes.Decode.md) | Reads values out of bytes. |
| [Bytes.Encode](Bytes.Encode.md) | Writes values as bytes. |
| [Char](Char.md) | Letters, digits and other characters. |
| [Checksum](Checksum.md) | Numbers that show whether bytes arrived as they were sent. |
| [Connection](Connection.md) | Sends and receives bytes over TCP, for protocols of your own. |
| [Connection.Kept](Connection.Kept.md) | Asks a device or server one thing at a time, over a kept TCP connection. |
| [Control](Control.md) | Runs control logic as a PLC does |
| [Debug](Debug.md) | Shows values while you write a program, and `todo` for what is not written yet. |
| [Dict](Dict.md) | A dictionary mapping unique keys to values. |
| [File](File.md) | Files that a host lets someone choose. A program's own files are in FileSystem. |
| [File.Download](File.Download.md) | Gives a file to whoever uses a host's program. |
| [File.Select](File.Select.md) | Asks whoever uses a host's program to choose files. |
| [FileSystem](FileSystem.md) | Files with text. |
| [FlatArray](FlatArray.md) | An array in one block of memory, for programs that change many items one after another |
| [Html](Html.md) | The parts of a page: headings, text, lists, tables, forms. |
| [Html.Attributes](Html.Attributes.md) | What a part of a page has: a class, a link, a value, a style. |
| [Html.Events](Html.Events.md) | The messages that a part of a page gives, such as when someone presses it. |
| [Html.Keyed](Html.Keyed.md) | Lists in a page whose items have names, so that they can move. |
| [Html.Lazy](Html.Lazy.md) | Parts of a page that are made again only when what they show changes. |
| [Http](Http.md) | Send HTTP requests. |
| [Jobs](Jobs.md) | Several loops and jobs in one program, and what goes between them. |
| [Json.Decode](Json.Decode.md) | Reads JSON into values. |
| [Json.Encode](Json.Encode.md) | Writes values as JSON. |
| [List](List.md) | Lists: map, filter, sort, fold and the like. |
| [Maybe](Maybe.md) | A value that may be missing. |
| [Message](Message.md) | Reads and writes messages of bytes. |
| [Modbus](Modbus.md) | Reads and writes equipment that speaks Modbus TCP |
| [Parser](Parser.md) | Reads text of any form into values, and says where it is wrong. |
| [Parser.Advanced](Parser.Advanced.md) | The same with your own types for what is wrong and where the parser was. |
| [Platform](Platform.md) | Programs without a page, for a host to run. |
| [Platform.Cmd](Platform.Cmd.md) | Work that a hosted program asks for. |
| [Platform.Sub](Platform.Sub.md) | Events that a hosted program listens to. |
| [Process](Process.md) | Waits, and runs tasks beside each other. |
| [Random](Random.md) | Random values of any kind. |
| [Regex](Regex.md) | Finds, replaces and splits text with JavaScript's patterns. |
| [Result](Result.md) | A value, or what went wrong. |
| [Schema](Schema.md) | One description of a type, beside it, that reads the type from JSON and writes it as JSON. |
| [Set](Set.md) | A set of unique values. |
| [Settings.Start](Settings.Start.md) | What the compiler calls when `main` takes a record. |
| [String](String.md) | Text: split, join, convert, trim and the like. |
| [Task](Task.md) | Work outside the program that may fail, one after the other. |
| [Terminal](Terminal.md) | Programs on the command line |
| [Time](Time.md) | The time now, time zones, days and months. |
| [Tuple](Tuple.md) | Pairs of values. |
| [Url](Url.md) | Takes a web address apart. |
| [Url.Builder](Url.Builder.md) | Makes a web address. |
| [Url.Parser](Url.Parser.md) | Turns the path of a web address into a value. |
| [Url.Parser.Query](Url.Parser.Query.md) | Reads what comes after the ? of a web address. |
| [VirtualDom](VirtualDom.md) | What Html is made of. A package of your own may need it. |
| [Web](Web.md) | A web server: routes, forms, pages and JSON. |
| [Web.Path](Web.Path.md) | Paths that match requests and make links. |
