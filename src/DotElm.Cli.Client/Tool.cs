using System;
using System.Collections.Generic;
using System.IO;
using System.Linq;
using System.Runtime.InteropServices;

namespace DotElm.Client;

/// The tool itself, which runs on .NET and lies in the same folder as this program.
static class Tool
{
    /// The versions of .NET that it runs on.
    static readonly int[] Versions = [10, 11];

    /// Without links: the command on the PATH is one.
    public static readonly string Folder = Path.GetDirectoryName(Environment.ProcessPath);

    /// Runs the tool in place of this program, with the same arguments. Gives an exit code only when that cannot be.
    public static int Become(string[] arguments)
    {
        var tool = Path.Combine(Folder, "dotelm.dll");
        if (!File.Exists(tool))
            return Problem($"dotelm is not complete: {tool} is missing. Install it again.");
        if (Candidates().Select(WithoutLinks).FirstOrDefault(IsUsable) is not { } root)
            return Problem(
                "dotelm needs .NET 10 or 11 with ASP.NET Core, and found neither. The .NET SDK has both: "
                    + "https://dotnet.microsoft.com/download. If it is there, set DOTNET_ROOT to its folder."
            );
        // What it starts finds the same .NET, also in a folder where another one is chosen.
        setenv("DOTNET_ROOT", root, 1);
        setenv("PATH", root + Path.PathSeparator + Environment.GetEnvironmentVariable("PATH"), 1);
        if (!HasCultures(root))
            setenv(NoCultures, "1", 0);
        var program = Path.Combine(root, "dotnet");
        string[] all = [program, tool, .. arguments];
        // The list ends with a null, and this program has ended before anything could be freed.
        execv(program, [.. all.Select(Marshal.StringToCoTaskMemUTF8), 0]);
        return Problem($"{program} could not be started.");
    }

    const string NoCultures = "DOTNET_SYSTEM_GLOBALIZATION_INVARIANT";

    /// Whether .NET will find ICU, which knows how each country writes dates and numbers. A small system can be without
    /// it, and then .NET only starts when it is told so.
    static bool HasCultures(string root)
    {
        // That of Nix brings its own, where nothing else finds it.
        if (root.StartsWith("/nix/", StringComparison.Ordinal))
            return true;
        for (var version = 90; version >= 50; version--)
            if (NativeLibrary.TryLoad($"libicuuc.so.{version}", out _))
                return true;
        return false;
    }

    static int Problem(string message)
    {
        Console.Error.WriteLine(message);
        return 2;
    }

    /// Folders that can have a .NET, best first: the one that was chosen, those on the PATH, and where it usually is.
    static IEnumerable<string> Candidates()
    {
        if (Environment.GetEnvironmentVariable("DOTNET_ROOT") is { Length: > 0 } chosen)
            yield return chosen;
        var folders = (Environment.GetEnvironmentVariable("PATH") ?? "").Split(Path.PathSeparator);
        foreach (var folder in folders.Where(folder => folder.Length > 0))
            yield return folder;
        var home = Environment.GetEnvironmentVariable("HOME") ?? "/";
        string[] usual = ["/usr/share/dotnet", "/usr/lib/dotnet", "/usr/lib64/dotnet", Path.Combine(home, ".dotnet")];
        foreach (var folder in usual)
            yield return folder;
        // The PATH of mise has only a program that chooses.
        var mise = Path.Combine(home, ".local/share/mise/installs/dotnet");
        if (Directory.Exists(mise))
            foreach (var folder in Directory.GetDirectories(mise).OrderDescending(StringComparer.Ordinal))
                yield return folder;
    }

    /// The folder that the dotnet in this one is really in.
    static string WithoutLinks(string folder)
    {
        var program = Path.Combine(folder, "dotnet");
        try
        {
            var real = File.ResolveLinkTarget(program, true)?.FullName ?? program;
            return Path.GetDirectoryName(Path.GetFullPath(real));
        }
        catch (IOException)
        {
            return folder;
        }
    }

    static bool IsUsable(string root)
    {
        bool Has(string part, int version)
        {
            var folder = Path.Combine(root, "shared", part);
            return Directory.Exists(folder) && Directory.EnumerateDirectories(folder, $"{version}.*").Any();
        }
        // Web programs need the second part, and the tool runs them.
        return File.Exists(Path.Combine(root, "dotnet"))
            && Versions.Any(version =>
                Has("Microsoft.NETCore.App", version) && Has("Microsoft.AspNetCore.App", version)
            );
    }

    [DllImport("libc")]
    static extern int setenv(
        [MarshalAs(UnmanagedType.LPUTF8Str)] string name,
        [MarshalAs(UnmanagedType.LPUTF8Str)] string value,
        int replaces
    );

    [DllImport("libc")]
    static extern int execv([MarshalAs(UnmanagedType.LPUTF8Str)] string program, IntPtr[] arguments);
}
