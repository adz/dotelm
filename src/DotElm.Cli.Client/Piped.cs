using System;
using System.IO;
using System.IO.Pipes;
using System.Text;
using System.Text.Encodings.Web;
using System.Text.Json;

namespace DotElm.Client;

/// `check --pipe` and `build --pipe`: sends one request to the compiler that `dotelm serve` started, which reads the
/// project, finds what changed and returns the finished text, and prints the answer exactly as the tool does.
static class Piped
{
    record Wish(bool IsBuild, string Project, string Pipe, bool IsJson, string Name, string Main);

    /// The exit code, or null when this is another command, which the tool itself knows.
    public static int? Answer(string[] arguments)
    {
        if (Read(arguments) is not { } wish)
            return null;
        string reply;
        try
        {
            reply = Ask(wish.Pipe, Request(wish));
        }
        catch (Exception problem) when (problem is IOException or TimeoutException)
        {
            Console.Error.WriteLine(
                $"No compiler is running on the pipe \"{wish.Pipe}\". Start one with dotelm serve."
            );
            return 2;
        }
        using var document = JsonDocument.Parse(reply);
        var answer = document.RootElement;
        if (answer.TryGetProperty("requestError", out var error))
        {
            Console.Error.WriteLine(
                $"{error.GetProperty("code").GetString()}: {error.GetProperty("message").GetString()}"
            );
            return 2;
        }
        return wish.IsBuild ? Built(answer, wish.IsJson) : Checked(answer, wish.IsJson);
    }

    static Wish Read(string[] arguments)
    {
        if (arguments.Length % 2 == 0 || arguments[0] is not ("check" or "build"))
            return null;
        var wish = new Wish(arguments[0] == "build", "", "", false, "Program", null);
        for (var index = 1; index < arguments.Length; index += 2)
        {
            var value = arguments[index + 1];
            wish = arguments[index] switch
            {
                "--project" => wish with { Project = value },
                "--pipe" => wish with { Pipe = value },
                "--format" when value is "text" or "json" => wish with { IsJson = value == "json" },
                "--name" => wish with { Name = value },
                "--main" => wish with { Main = value },
                _ => null,
            };
            if (wish == null)
                return null;
        }
        return wish.Project.Length == 0 || wish.Pipe.Length == 0 ? null : wish;
    }

    static string Request(Wish wish)
    {
        using var written = new MemoryStream();
        var options = new JsonWriterOptions { Encoder = JavaScriptEncoder.UnsafeRelaxedJsonEscaping };
        using (var writer = new Utf8JsonWriter(written, options))
        {
            writer.WriteStartObject();
            writer.WriteNumber("protocol", 1);
            writer.WriteString("op", wish.IsBuild ? "buildProject" : "check");
            writer.WriteString("project", Path.GetFullPath(wish.Project));
            if (wish.IsBuild)
            {
                writer.WriteString("name", wish.Name);
                writer.WriteString("main", wish.Main);
                writer.WriteNull("roots");
            }
            writer.WriteEndObject();
        }
        return Encoding.UTF8.GetString(written.ToArray());
    }

    static string Ask(string name, string request)
    {
        using var pipe = new NamedPipeClientStream(".", name, PipeDirection.InOut, PipeOptions.CurrentUserOnly);
        pipe.Connect(500);
        pipe.Write(Encoding.UTF8.GetBytes(request + "\n"));
        using var reader = new StreamReader(pipe, new UTF8Encoding(false));
        return reader.ReadLine() ?? throw new IOException("The compiler closed the connection.");
    }

    static int Built(JsonElement answer, bool isJson)
    {
        var built = answer.GetProperty("build");
        if (isJson)
            Console.WriteLine(answer.GetRawText());
        else
        {
            Console.Write(answer.GetProperty("text").GetString());
            foreach (var error in built.GetProperty("errors").EnumerateArray())
                Console.WriteLine(error.GetString());
        }
        return built.GetProperty("loaded").GetBoolean() ? 0 : 1;
    }

    static int Checked(JsonElement answer, bool isJson)
    {
        var errors = answer.GetProperty("diagnostics");
        if (isJson)
        {
            var notices = answer.TryGetProperty("notices", out var found) ? ",\"notices\":" + found.GetRawText() : "";
            Console.WriteLine($"{{\"version\":1,\"diagnostics\":{errors.GetRawText()}{notices}}}");
        }
        else
            Console.Write(answer.GetProperty("text").GetString());
        return errors.GetArrayLength() == 0 ? 0 : 1;
    }
}
