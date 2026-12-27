using System.Reflection.Metadata;
using System.Reflection.Metadata.Ecma335;

namespace DotElm.Assembling;

/// <summary>Where a debugger finds a source, and the SHA-256 of what is in it, if that is known.</summary>
public readonly record struct Source(string Path, byte[] Hash);

/// <summary>What a debugger reads: which lines of which source the instructions of each method come from.</summary>
sealed class Symbols(Func<string, Source> sourceOf)
{
    static readonly Guid Sha256 = new("8829d00f-11b8-4213-878b-770e8597ac16");

    readonly Dictionary<string, DocumentHandle> documents = [];
    ImportScopeHandle outside;

    public MetadataBuilder Rows { get; } = new();

    public void Method(ReadOnlySpan<char> source, StandaloneSignatureHandle locals, List<Point> points)
    {
        if (points.Count == 0)
            Rows.AddMethodDebugInformation(default, default);
        else
            Rows.AddMethodDebugInformation(Document(source.ToString()), Lines(locals, points));
    }

    /// <summary>What the locals of the method that was added last are called.</summary>
    public void Names(SortedDictionary<int, string> names, int length)
    {
        if (names.Count == 0)
            return;
        if (outside.IsNil)
            outside = Rows.AddImportScope(default, default);
        var first = MetadataTokens.LocalVariableHandle(Rows.GetRowCount(TableIndex.LocalVariable) + 1);
        foreach (var (local, name) in names)
            Rows.AddLocalVariable(LocalVariableAttributes.None, local, Rows.GetOrAddString(name));
        var method = MetadataTokens.MethodDefinitionHandle(Rows.GetRowCount(TableIndex.MethodDebugInformation));
        Rows.AddLocalScope(method, outside, first, default, 0, length);
    }

    DocumentHandle Document(string path)
    {
        if (documents.TryGetValue(path, out var known))
            return known;
        var source = sourceOf(path);
        var (kind, hash) =
            source.Hash.Length > 0 ? (Rows.GetOrAddGuid(Sha256), Rows.GetOrAddBlob(source.Hash)) : (default, default);
        return documents[path] = Rows.AddDocument(Rows.GetOrAddDocumentName(source.Path), kind, hash, default);
    }

    /// <summary>The offsets and places, each as its difference from the one before.</summary>
    BlobHandle Lines(StandaloneSignatureHandle locals, List<Point> points)
    {
        var to = new BlobBuilder();
        to.WriteCompressedInteger(MetadataTokens.GetRowNumber(locals));
        var before = points[0];
        for (var index = 0; index < points.Count; index++)
        {
            var point = points[index];
            to.WriteCompressedInteger(index == 0 ? point.Offset : point.Offset - before.Offset);
            to.WriteCompressedInteger(point.LastLine - point.Line);
            if (point.LastLine == point.Line)
                to.WriteCompressedInteger(point.LastColumn - point.Column);
            else
                to.WriteCompressedSignedInteger(point.LastColumn - point.Column);
            if (index == 0)
            {
                to.WriteCompressedInteger(point.Line);
                to.WriteCompressedInteger(point.Column);
            }
            else
            {
                to.WriteCompressedSignedInteger(point.Line - before.Line);
                to.WriteCompressedSignedInteger(point.Column - before.Column);
            }
            before = point;
        }
        return Rows.GetOrAddBlob(to);
    }
}
