using System;
using System.IO;
using System.IO.Pipes;
using System.Text;
using System.Text.Json;

// A native-AOT client for `check --pipe` and `build --pipe`. It sends one request to the running
// compiler, which reads the project, finds what changed and returns the finished text, and prints
// the answer exactly as termacy-elm does. It never loads the compiler: it only speaks the pipe.

string operation = "check",
    project = "",
    pipe = "",
    format = "text",
    name = "Program",
    main = null;
for (int i = 0; i < args.Length; i++)
{
    switch (args[i])
    {
        case "check":
            operation = "check";
            break;
        case "build":
            operation = "build";
            break;
        case "--project":
            project = args[++i];
            break;
        case "--pipe":
            pipe = args[++i];
            break;
        case "--format":
            format = args[++i];
            break;
        case "--name":
            name = args[++i];
            break;
        case "--main":
            main = args[++i];
            break;
        default:
            Console.Error.WriteLine(
                "usage: termacy-aot-client check|build --project DIR --pipe NAME [--format text|json] [--name NAME] [--main Main.main]"
            );
            return 2;
    }
}
if (project.Length == 0 || pipe.Length == 0)
{
    Console.Error.WriteLine(
        "usage: termacy-aot-client check|build --project DIR --pipe NAME [--format text|json] [--name NAME] [--main Main.main]"
    );
    return 2;
}

string request;
using (var ms = new MemoryStream())
using (
    var w = new Utf8JsonWriter(
        ms,
        new JsonWriterOptions { Encoder = System.Text.Encodings.Web.JavaScriptEncoder.UnsafeRelaxedJsonEscaping }
    )
)
{
    w.WriteStartObject();
    w.WriteNumber("protocol", 1);
    w.WriteString("op", operation == "check" ? "check" : "buildProject");
    w.WriteString("project", Path.GetFullPath(project));
    if (operation == "build")
    {
        w.WriteString("name", name);
        if (main == null)
            w.WriteNull("main");
        else
            w.WriteString("main", main);
        w.WriteNull("roots");
    }
    w.WriteEndObject();
    w.Flush();
    request = Encoding.UTF8.GetString(ms.ToArray());
}

string reply;
try
{
    using var conn = new NamedPipeClientStream(".", pipe, PipeDirection.InOut, PipeOptions.CurrentUserOnly);
    conn.Connect(5000);
    var reader = new StreamReader(conn, new UTF8Encoding(false), false, 65536, true);
    var writer = new StreamWriter(conn, new UTF8Encoding(false), 65536, true) { NewLine = "\n" };
    writer.WriteLine(request);
    writer.Flush();
    reply = reader.ReadLine() ?? throw new IOException("The compiler closed the connection.");
}
catch (IOException)
{
    Console.Error.WriteLine($"No compiler is running on the pipe \"{pipe}\". Start one with termacy-elm serve.");
    return 2;
}
catch (TimeoutException)
{
    Console.Error.WriteLine($"No compiler is running on the pipe \"{pipe}\". Start one with termacy-elm serve.");
    return 2;
}

using var doc = JsonDocument.Parse(reply);
var rootEl = doc.RootElement;
if (rootEl.TryGetProperty("requestError", out var err))
{
    Console.Error.WriteLine($"{err.GetProperty("code").GetString()}: {err.GetProperty("message").GetString()}");
    return 2;
}
var diags = rootEl.GetProperty("diagnostics");
if (operation == "build")
{
    var built = rootEl.GetProperty("build");
    if (format == "json")
        Console.WriteLine(reply);
    else
    {
        Console.Write(rootEl.GetProperty("text").GetString());
        foreach (var error in built.GetProperty("errors").EnumerateArray())
            Console.WriteLine(error.GetString());
    }
    return built.GetProperty("loaded").GetBoolean() ? 0 : 1;
}
if (format == "json")
{
    var notices = rootEl.TryGetProperty("notices", out var found) ? ",\"notices\":" + found.GetRawText() : "";
    Console.WriteLine($"{{\"version\":1,\"diagnostics\":{diags.GetRawText()}{notices}}}");
}
else
    Console.Write(rootEl.GetProperty("text").GetString());
return diags.GetArrayLength() == 0 ? 0 : 1;
