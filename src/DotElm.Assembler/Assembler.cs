using System.Collections.Immutable;
using System.Reflection;
using System.Reflection.Metadata;
using System.Reflection.Metadata.Ecma335;
using System.Reflection.PortableExecutable;
using System.Security.Cryptography;

namespace DotElm.Assembling;

/// <summary>
/// Writes a .NET assembly from the text that <c>Classes.elm</c> makes of a program. The compiler has chosen everything:
/// here names become numbers, and text becomes bytes. Equal texts give equal bytes.
/// </summary>
public static class Assembler
{
    /// <summary>What a method of a library is called in the text of a program.</summary>
    public static string NameOf(MethodInfo method) => Outside.Name(method);

    /// <param name="libraries">The assemblies that the program may use, besides .NET's own.</param>
    /// <param name="sourceOf">The source that the compiler knows by this path.</param>
    public static byte[] Write(
        string name,
        string text,
        IReadOnlyList<Assembly> libraries,
        Func<string, Source> sourceOf
    )
    {
        var (classes, types) = ProgramText.Read(text);
        var rows = new MetadataBuilder();
        var references = new References(rows, libraries, types);
        var identity = rows.ReserveGuid();
        rows.AddModule(0, rows.GetOrAddString(name + ".dll"), identity.Handle, default, default);
        rows.AddAssembly(
            rows.GetOrAddString(name),
            new Version(0, 0, 0, 0),
            default,
            default,
            default,
            AssemblyHashAlgorithm.None
        );
        Declare(classes, text, rows, references);
        var code = new BlobBuilder(1 << 16);
        var symbols = new Symbols(sourceOf);
        Methods(classes, text, rows, references, code, symbols);
        About(classes, text, rows, references);
        return Image(name, rows, code, symbols.Rows, identity);
    }

    /// <summary>Gives each class, field and method its row, so that code can refer to those that come later.</summary>
    static void Declare(List<ClassText> classes, string text, MetadataBuilder rows, References references)
    {
        for (var index = 0; index < classes.Count; index++)
            references.Classes.Add(classes[index].Name, MetadataTokens.TypeDefinitionHandle(index + 2));
        int fields = 1,
            methods = 1;
        TypeDefinitionHandle Type(int attributes, StringHandle space, string own, EntityHandle parent) =>
            rows.AddTypeDefinition(
                (TypeAttributes)attributes,
                space,
                rows.GetOrAddString(own),
                parent,
                MetadataTokens.FieldDefinitionHandle(fields),
                MetadataTokens.MethodDefinitionHandle(methods)
            );
        Type(0, default, "<Module>", default);
        foreach (var item in classes)
        {
            var (around, space, own) = Named(item.Name);
            var extends = item.Extends.Length == 0 ? "object" : item.Extends.Of(text);
            var handle = Type(
                item.Attributes,
                space.Length == 0 ? default : rows.GetOrAddString(space),
                own,
                (item.Attributes & 0x20) != 0 ? default : references.Type(extends)
            );
            if (around is not null)
                rows.AddNestedType(handle, references.Classes[around]);
            foreach (var field in item.Fields)
            {
                var signature = references.Field(field.Type.Of(text));
                rows.AddFieldDefinition((FieldAttributes)field.Attributes, rows.GetOrAddString(field.Name), signature);
                field.Own = new Own(MetadataTokens.FieldDefinitionHandle(fields++), signature, 0, 0);
                Known(field.Own, field.Name, field.Id);
            }
            foreach (var method in item.Methods)
            {
                var isStatic = (method.Attributes & 0x10) != 0;
                var gives = method.Returns.Of(text);
                var signature = references.Method(isStatic, method.Count, method.Takes.Of(text), gives, out var takes);
                var leaves = gives is "void" or "init" ? 0 : 1;
                if (!isStatic)
                    takes++;
                method.Own = new Own(MetadataTokens.MethodDefinitionHandle(methods++), signature, takes, leaves);
                Known(method.Own, method.Name, method.Id);
            }
            void Known(Own made, string called, string? id)
            {
                // Methods of a module can share a name, and are known by their numbers.
                references.Members.TryAdd($"{item.Name}::{called}", made);
                if (id is not null)
                    references.Members.Add(id, made);
            }
        }
    }

    /// <summary>The class around it, its namespace, and its own name. With <c>^</c> it has only a name.</summary>
    static (string? Around, string Space, string Own) Named(string name)
    {
        if (name[0] == '^')
            return (null, "", name);
        var slash = name.LastIndexOf('/');
        if (slash > 0)
            return (name[..slash], "", name[(slash + 1)..]);
        var dot = name.LastIndexOf('.');
        return dot > 0 ? (null, name[..dot], name[(dot + 1)..]) : (null, "", name);
    }

    static void Methods(
        List<ClassText> classes,
        string text,
        MetadataBuilder rows,
        References references,
        BlobBuilder to,
        Symbols symbols
    )
    {
        var bodies = new MethodBodyStreamEncoder(to);
        var code = new Code(rows, references);
        var parameter = 1;
        foreach (var method in classes.SelectMany(item => item.Methods))
        {
            code.Write(method.Code.Of(text));
            var locals = references.Locals(method.Locals.Of(text));
            var body = bodies.AddMethodBody(code.Bytes.Length, code.Deepest, localVariablesSignature: locals);
            new BlobWriter(body.Instructions).WriteBytes(code.Bytes.ToArray());
            rows.AddMethodDefinition(
                (MethodAttributes)method.Attributes,
                (MethodImplAttributes)method.Compiled,
                rows.GetOrAddString(method.Name),
                method.Own.Signature,
                body.Offset,
                MetadataTokens.ParameterHandle(parameter)
            );
            if (method.Names.Length > 0)
            {
                var number = 1;
                foreach (var named in method.Names.Of(text).ToString().Split(' '))
                {
                    rows.AddParameter(ParameterAttributes.None, rows.GetOrAddString(named), number++);
                    parameter++;
                }
            }
            symbols.Method(method.Source.Of(text), locals, code.Points);
            symbols.Names(code.Names, code.Bytes.Length);
        }
    }

    /// <summary>What .NET wants in the order of the rows it is about, such as interfaces.</summary>
    static void About(List<ClassText> classes, string text, MetadataBuilder rows, References references)
    {
        var generic = new List<(EntityHandle Owner, int Count, List<Need> Needs)>();
        for (var index = 0; index < classes.Count; index++)
        {
            var item = classes[index];
            var self = MetadataTokens.TypeDefinitionHandle(index + 2);
            generic.Add((self, item.Count, item.Needs));
            Properties(self, item, text, rows, references);
            foreach (
                var contract in item
                    .Implements.Select(contract => references.Type(contract.Of(text)))
                    .OrderBy(CodedIndex.TypeDefOrRefOrSpec)
            )
                rows.AddInterfaceImplementation(self, contract);
            foreach (var own in item.Methods)
            {
                generic.Add((own.Own.Handle, own.Count, own.Needs));
            }
            foreach (var (own, other) in item.Overrides)
            {
                var replaced = references.Member(other.Of(text)).Token;
                rows.AddMethodImplementation(self, own.Own.Handle, MetadataTokens.EntityHandle(replaced));
            }
        }
        foreach (var (owner, count, needs) in generic.OrderBy(item => CodedIndex.TypeOrMethodDef(item.Owner)))
            for (var index = 0; index < count; index++)
            {
                var letter = index < 26 ? ((char)('A' + index)).ToString() : $"A{index}";
                var made = rows.AddGenericParameter(owner, default, rows.GetOrAddString(letter), index);
                foreach (var need in needs.Where(need => need.Index == index))
                    rows.AddGenericParameterConstraint(made, references.Type(need.Type.Of(text)));
            }
    }

    /// <summary>The properties of a class, and for compilers which of them a new object has to be given.</summary>
    static void Properties(
        TypeDefinitionHandle self,
        ClassText item,
        string text,
        MetadataBuilder rows,
        References references
    )
    {
        var required = new List<EntityHandle>();
        for (var number = 0; number < item.Properties.Count; number++)
        {
            var (name, get, set) = item.Properties[number];
            var isStatic = (get.Attributes & 0x10) != 0;
            var signature = new BlobBuilder();
            signature.WriteByte((byte)(isStatic ? 0x08 : 0x28));
            signature.WriteCompressedInteger(0);
            references.Encode(signature, get.Returns.Of(text));
            var property = rows.AddProperty(default, rows.GetOrAddString(name), rows.GetOrAddBlob(signature));
            if (number == 0)
                rows.AddPropertyMap(self, property);
            var getter = (MethodDefinitionHandle)get.Own.Handle;
            rows.AddMethodSemantics(property, MethodSemanticsAttributes.Getter, getter);
            if (set is null)
                continue;
            var setter = (MethodDefinitionHandle)set.Own.Handle;
            rows.AddMethodSemantics(property, MethodSemanticsAttributes.Setter, setter);
            required.Add(property);
        }
        if (required.Count == 0)
            return;
        var attribute = references.Member("System.Runtime.CompilerServices.RequiredMemberAttribute").Token;
        // Version 1, and no named arguments.
        var nothing = rows.GetOrAddBlob((byte[])[1, 0, 0, 0]);
        foreach (var owner in required.Prepend(self))
            rows.AddCustomAttribute(owner, MetadataTokens.EntityHandle(attribute), nothing);
    }

    static byte[] Image(
        string name,
        MetadataBuilder rows,
        BlobBuilder code,
        MetadataBuilder symbols,
        ReservedBlob<GuidHandle> identity
    )
    {
        static BlobContentId ContentId(IEnumerable<Blob> blobs)
        {
            using var hash = IncrementalHash.CreateHash(HashAlgorithmName.SHA256);
            foreach (var blob in blobs)
                hash.AppendData(blob.GetBytes());
            return BlobContentId.FromHash(hash.GetHashAndReset());
        }
        var portable = new BlobBuilder();
        var id = new PortablePdbBuilder(symbols, rows.GetRowCounts(), default, ContentId).Serialize(portable);
        var debug = new DebugDirectoryBuilder();
        debug.AddCodeViewEntry(name + ".pdb", id, 0x0100);
        debug.AddEmbeddedPortablePdbEntry(portable, 0x0100);
        debug.AddReproducibleEntry();
        var header = new PEHeaderBuilder(imageCharacteristics: Characteristics.ExecutableImage | Characteristics.Dll);
        var image = new ManagedPEBuilder(
            header,
            new MetadataRootBuilder(rows),
            code,
            debugDirectoryBuilder: debug,
            deterministicIdProvider: ContentId
        );
        var to = new BlobBuilder();
        var content = image.Serialize(to);
        new BlobWriter(identity.Content).WriteGuid(content.Guid);
        return to.ToArray();
    }
}
