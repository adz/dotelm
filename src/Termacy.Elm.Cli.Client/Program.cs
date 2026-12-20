using System;
using System.Collections.Generic;
using System.Globalization;
using System.IO;
using System.IO.Pipes;
using System.Security.Cryptography;
using System.Text;
using System.Text.Json;

// A native-AOT client for `check --pipe` and `build --pipe`. It reads only the files whose
// digest the running compiler does not already have, sends one request, and prints the answer
// exactly as termacy-elm does. It never loads the compiler: it only speaks the pipe.

string operation = "check", project = "", pipe = "", format = "text", name = "Program", main = null;
for (int i = 0; i < args.Length; i++)
{
    switch (args[i])
    {
        case "check": operation = "check"; break;
        case "build": operation = "build"; break;
        case "--project": project = args[++i]; break;
        case "--pipe": pipe = args[++i]; break;
        case "--format": format = args[++i]; break;
        case "--name": name = args[++i]; break;
        case "--main": main = args[++i]; break;
        default:
            Console.Error.WriteLine("usage: termacy-aot-client check|build --project DIR --pipe NAME [--format text|json] [--name NAME] [--main Main.main]");
            return 2;
    }
}
if (project.Length == 0 || pipe.Length == 0)
{
    Console.Error.WriteLine("usage: termacy-aot-client check|build --project DIR --pipe NAME [--format text|json] [--name NAME] [--main Main.main]");
    return 2;
}

var root = Path.Combine(project, "src");
var files = new List<(string id, string path)>();
if (Directory.Exists(root))
{
    var found = Directory.GetFiles(root, "*.elm", SearchOption.AllDirectories);
    Array.Sort(found, StringComparer.Ordinal);
    foreach (var path in found)
    {
        var rel = Path.GetRelativePath(root, path).Replace('\\', '/');
        var mod = rel.Substring(0, rel.Length - 4).Split('/');
        files.Add((string.Join('.', mod), "src/" + rel));
    }
}

// Digests are remembered by full path, size and last-write time so an unchanged file is
// neither read nor hashed. A digest is only remembered when the file's time is at least
// two seconds older than the moment it was read (Git's rule), so a file written just now
// is read again next time even if a coarse clock would give a later write the same stamp.
var cacheDir = Environment.GetEnvironmentVariable("XDG_CACHE_HOME");
if (string.IsNullOrEmpty(cacheDir))
    cacheDir = Path.Combine(Environment.GetFolderPath(Environment.SpecialFolder.UserProfile), ".cache");
var cachePath = Path.Combine(cacheDir, "termacy-elm", "aot-digests-" + Convert.ToHexStringLower(SHA256.HashData(Encoding.UTF8.GetBytes(Path.GetFullPath(project))).AsSpan(0, 8)) + ".json");

var cache = new Dictionary<string, (long size, long mtime, string digest)>();
try
{
    if (File.Exists(cachePath))
    {
        using var cacheDoc = JsonDocument.Parse(File.ReadAllText(cachePath));
        foreach (var entry in cacheDoc.RootElement.EnumerateObject())
        {
            var v = entry.Value;
            cache[entry.Name] = (v.GetProperty("size").GetInt64(), v.GetProperty("mtime").GetInt64(), v.GetProperty("digest").GetString());
        }
    }
}
catch { cache.Clear(); }

var texts = new Dictionary<string, string>();
string ReadFile(string path)
{
    try { return File.ReadAllText(path); }
    catch (UnauthorizedAccessException e) { Console.Error.WriteLine(e.Message); Environment.Exit(2); throw; }
    catch (IOException e) { Console.Error.WriteLine(e.Message); Environment.Exit(2); throw; }
}
string DigestOf(string path)
{
    if (!texts.TryGetValue(path, out var text))
    {
        text = ReadFile(path);
        texts[path] = text;
    }
    return Convert.ToHexStringLower(SHA256.HashData(Encoding.UTF8.GetBytes(text)));
}

var sources = new List<(string id, string path, string digest)>();
foreach (var (id, rel) in files)
{
    var full = Path.Combine(project, rel);
    var info = new FileInfo(full);
    var mtime = info.LastWriteTimeUtc;
    if (cache.TryGetValue(full, out var entry) && entry.size == info.Length && entry.mtime == mtime.Ticks)
        sources.Add((id, rel, entry.digest));
    else
    {
        var digest = DigestOf(full);
        // Remember it only once it can no longer be racing a write: two seconds old.
        if (DateTime.UtcNow - mtime >= TimeSpan.FromSeconds(2))
            cache[full] = (info.Length, mtime.Ticks, digest);
        else
            cache.Remove(full);
        sources.Add((id, rel, digest));
    }
}

string Ask(StreamReader reader, StreamWriter writer, string line)
{
    writer.WriteLine(line); writer.Flush();
    var reply = reader.ReadLine();
    return reply ?? throw new IOException("The compiler closed the connection.");
}

string reply;
try
{
    using var conn = new NamedPipeClientStream(".", pipe, PipeDirection.InOut, PipeOptions.CurrentUserOnly);
    conn.Connect(5000);
    var reader = new StreamReader(conn, new UTF8Encoding(false), false, 65536, true);
    var writer = new StreamWriter(conn, new UTF8Encoding(false), 65536, true) { NewLine = "\n" };

    var status = Ask(reader, writer, "{\"protocol\":1,\"op\":\"status\"}");
    long version;
    var had = new Dictionary<string, (string path, string digest)>();
    using (var d = JsonDocument.Parse(status))
    {
        version = d.RootElement.GetProperty("version").GetInt64() + 1;
        foreach (var item in d.RootElement.GetProperty("sources").EnumerateArray())
        {
            var key = item.GetProperty("package").GetString() + "\u0001" + item.GetProperty("module").GetString();
            had[key] = (item.GetProperty("path").GetString(), item.GetProperty("digest").GetString());
        }
    }

    string request;
    using (var ms = new MemoryStream())
    using (var w = new Utf8JsonWriter(ms, new JsonWriterOptions { Encoder = System.Text.Encodings.Web.JavaScriptEncoder.UnsafeRelaxedJsonEscaping }))
    {
        w.WriteStartObject();
        w.WriteNumber("protocol", 1);
        // The client command is `check`, but the wire operation for a check is `edit`.
        w.WriteString("op", operation == "check" ? "edit" : "build");
        w.WriteNumber("version", version);
        w.WriteBoolean("reloadCatalog", false);
        w.WriteStartArray("edits");
        var wanted = new HashSet<string>();
        foreach (var s in sources) wanted.Add("app\u0001" + s.id);
        foreach (var (key, _) in had) if (!wanted.Contains(key))
        {
            var mod = key.Substring(key.IndexOf('\u0001') + 1);
            w.WriteStartObject(); w.WriteString("op", "remove"); w.WriteString("package", "app"); w.WriteString("module", mod); w.WriteEndObject();
        }
        foreach (var s in sources)
        {
            var key = "app\u0001" + s.id;
            if (!had.TryGetValue(key, out var old) || old != (s.path, s.digest))
            {
                var full = Path.Combine(project, s.path);
                w.WriteStartObject(); w.WriteString("op", "replace"); w.WriteString("package", "app"); w.WriteString("module", s.id);
                w.WriteString("path", s.path); w.WriteString("text", texts.TryGetValue(full, out var t) ? t : ReadFile(full)); w.WriteEndObject();
            }
        }
        w.WriteEndArray();
        if (operation == "build")
        {
            w.WriteString("name", name);
            if (main != null) w.WriteString("main", main); else w.WriteNull("main");
            w.WriteNull("roots");
        }
        w.WriteEndObject();
        w.Flush();
        request = Encoding.UTF8.GetString(ms.ToArray());
    }
    reply = Ask(reader, writer, request);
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

// Save the digests we learned, so the next run reads and hashes less.
try
{
    Directory.CreateDirectory(Path.GetDirectoryName(cachePath));
    using var ms = new MemoryStream();
    using (var w = new Utf8JsonWriter(ms, new JsonWriterOptions { Indented = false }))
    {
        w.WriteStartObject();
        foreach (var (path, entry) in cache)
        {
            w.WriteStartObject(path);
            w.WriteNumber("size", entry.size);
            w.WriteNumber("mtime", entry.mtime);
            w.WriteString("digest", entry.digest);
            w.WriteEndObject();
        }
        w.WriteEndObject();
        w.Flush();
    }
    // Write beside the cache and rename, so a reader never sees half a file.
    var tmp = cachePath + "." + Environment.ProcessId + ".tmp";
    File.WriteAllText(tmp, Encoding.UTF8.GetString(ms.ToArray()));
    File.Move(tmp, cachePath, overwrite: true);
}
catch { /* a cache write failure must not change the answer */ }

static string OneLine(string text)
{
    var b = new StringBuilder();
    foreach (var c in text)
    {
        if (char.IsControl(c) || c == '\u2028' || c == '\u2029')
        {
            switch (c)
            {
                case '\n': b.Append("\\n"); break;
                case '\r': b.Append("\\r"); break;
                case '\t': b.Append("\\t"); break;
                default: b.Append("\\u").Append(((int)c).ToString("x4", CultureInfo.InvariantCulture)); break;
            }
        }
        else b.Append(c);
    }
    return b.ToString();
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
        PrintDiagnosticsText(diags);
        foreach (var error in built.GetProperty("errors").EnumerateArray())
            Console.WriteLine(error.GetString());
    }
    return built.GetProperty("loaded").GetBoolean() ? 0 : 1;
}
if (format == "json")
{
    Console.WriteLine("{\"version\":1,\"diagnostics\":" + diags.GetRawText() + "}");
}
else
{
    PrintDiagnosticsText(diags);
}
return diags.GetArrayLength() == 0 ? 0 : 1;

void PrintDiagnosticsText(JsonElement diagnostics)
{
    var items = new List<JsonElement>();
    foreach (var item in diagnostics.EnumerateArray()) items.Add(item.Clone());
    items.Sort((a, b) =>
    {
        int c = string.CompareOrdinal(a.GetProperty("path").GetString(), b.GetProperty("path").GetString());
        if (c != 0) return c;
        c = a.GetProperty("range").GetProperty("start").GetProperty("offset").GetInt32()
            .CompareTo(b.GetProperty("range").GetProperty("start").GetProperty("offset").GetInt32());
        if (c != 0) return c;
        return string.CompareOrdinal(a.GetProperty("code").GetString(), b.GetProperty("code").GetString());
    });
    var sb = new StringBuilder();
    foreach (var item in items)
    {
        var start = item.GetProperty("range").GetProperty("start");
        sb.Append(OneLine(item.GetProperty("path").GetString())).Append(':')
          .Append(start.GetProperty("line").GetInt32().ToString(CultureInfo.InvariantCulture)).Append(':')
          .Append(start.GetProperty("column").GetInt32().ToString(CultureInfo.InvariantCulture))
          .Append(": ").Append(item.GetProperty("code").GetString())
          .Append(": expected ").Append(OneLine(item.GetProperty("expected").GetString()))
          .Append("; found ").Append(OneLine(item.GetProperty("found").GetString()))
          .Append(". ").Append(OneLine(item.GetProperty("hint").GetString())).Append('\n');
        var related = new List<JsonElement>();
        foreach (var rel in item.GetProperty("related").EnumerateArray()) related.Add(rel.Clone());
        related.Sort((a, b) =>
        {
            int c = string.CompareOrdinal(a.GetProperty("path").GetString(), b.GetProperty("path").GetString());
            if (c != 0) return c;
            return a.GetProperty("range").GetProperty("start").GetProperty("offset").GetInt32()
                .CompareTo(b.GetProperty("range").GetProperty("start").GetProperty("offset").GetInt32());
        });
        foreach (var rel in related)
        {
            var rs = rel.GetProperty("range").GetProperty("start");
            sb.Append("  ").Append(OneLine(rel.GetProperty("path").GetString())).Append(':')
              .Append(rs.GetProperty("line").GetInt32().ToString(CultureInfo.InvariantCulture)).Append(':')
              .Append(rs.GetProperty("column").GetInt32().ToString(CultureInfo.InvariantCulture))
              .Append(": ").Append(OneLine(rel.GetProperty("message").GetString())).Append('\n');
        }
    }
    Console.Write(sb.ToString());
}
