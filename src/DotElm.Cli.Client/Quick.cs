using System;
using System.IO;
using System.IO.Pipes;
using System.Text;

namespace DotElm.Client;

/// `check --project DIR` with nothing else: asks the checker that stayed after an earlier check, when there is one.
/// Resident.fs has the other side.
static class Quick
{
    /// The exit code, or null when nobody answered to the end. Then nothing has been printed.
    public static int? Answer(string[] arguments)
    {
        if (arguments is not ["check", "--project", var project] || OperatingSystem.IsWindows())
            return null;
        try
        {
            var note = File.ReadAllText(Path.Combine(project, "obj", "dotelm", "checker"));
            using var pipe = new NamedPipeClientStream(
                ".",
                note.Replace(' ', '-'),
                PipeDirection.InOut,
                PipeOptions.CurrentUserOnly
            );
            // One that runs is there at once.
            pipe.Connect(0);
            pipe.Write(Encoding.UTF8.GetBytes($"quick {Tool.Folder}\n"));
            using var answer = new StreamReader(pipe, new UTF8Encoding(false));
            return Heard(answer);
        }
        catch (Exception problem)
            when (problem is IOException or TimeoutException or UnauthorizedAccessException or ArgumentException)
        {
            return null;
        }
    }

    static int? Heard(StreamReader answer)
    {
        var said = new StringBuilder();
        var aside = new StringBuilder();
        while (answer.ReadLine() is { Length: > 0 } line)
        {
            switch (line[0])
            {
                case 'T':
                    said.Append(Plain(line));
                    break;
                case 'A':
                    aside.Append(Plain(line).TrimEnd()).Append('\n');
                    break;
                case 'C':
                    Print(Console.OpenStandardError(), aside);
                    Print(Console.OpenStandardOutput(), said);
                    return int.Parse(line.AsSpan(1));
                default:
                    return null;
            }
        }
        return null;
    }

    static void Print(Stream stream, StringBuilder words)
    {
        if (words.Length > 0)
            stream.Write(Encoding.UTF8.GetBytes(words.ToString()));
    }

    /// The text of a line, after its first letter. Told.fs reads the same.
    static string Plain(string line)
    {
        var made = new StringBuilder(line.Length);
        for (var index = 1; index < line.Length; index++)
        {
            if (line[index] != '\\')
            {
                made.Append(line[index]);
                continue;
            }
            index++;
            made.Append(
                line[index] switch
                {
                    't' => '\t',
                    'n' => '\n',
                    'r' => '\r',
                    var other => other,
                }
            );
        }
        return made.ToString();
    }
}
