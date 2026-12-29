using System.Reflection;
using System.Reflection.Metadata;
using System.Reflection.Metadata.Ecma335;

namespace DotElm.Assembling;

/// <summary>What a program uses of .NET and of the libraries, as rows of its own file.</summary>
sealed class Outside(MetadataBuilder rows, IReadOnlyList<Assembly> libraries)
{
    const BindingFlags Any = BindingFlags.Public | BindingFlags.NonPublic | BindingFlags.Static | BindingFlags.Instance;

    /// <summary>The same as the libraries of the tool are built for.</summary>
    static readonly Version OldestDotnet = new(8, 0, 0, 0);

    readonly Dictionary<Assembly, AssemblyReferenceHandle> assemblies = [];
    readonly Dictionary<Type, EntityHandle> types = [];
    readonly Dictionary<(string, int), Type> found = [];

    /// <summary>The number that a signature has for a basic type.</summary>
    public static readonly Dictionary<Type, byte> Basic = new()
    {
        [typeof(void)] = 0x01,
        [typeof(bool)] = 0x02,
        [typeof(char)] = 0x03,
        [typeof(sbyte)] = 0x04,
        [typeof(byte)] = 0x05,
        [typeof(short)] = 0x06,
        [typeof(ushort)] = 0x07,
        [typeof(int)] = 0x08,
        [typeof(uint)] = 0x09,
        [typeof(long)] = 0x0a,
        [typeof(ulong)] = 0x0b,
        [typeof(float)] = 0x0c,
        [typeof(double)] = 0x0d,
        [typeof(string)] = 0x0e,
        [typeof(nint)] = 0x18,
        [typeof(nuint)] = 0x19,
        [typeof(object)] = 0x1c,
    };

    /// <summary>The class with this name and as many type parameters, for a nested one those of its owner.</summary>
    public Type Find(string name, int count)
    {
        if (found.TryGetValue((name, count), out var known))
            return known;
        var parts = name.Split('/');
        if (count > 0)
            parts[0] += $"`{count}";
        var full = string.Join('+', parts);
        foreach (var assembly in (IEnumerable<Assembly>)[.. libraries, typeof(object).Assembly])
            if (assembly.GetType(full) is { } type)
                return found[(name, count)] = type;
        throw new InvalidDataException($"No library has the class {name} with {count} type parameters.");
    }

    AssemblyReferenceHandle Reference(Assembly assembly)
    {
        if (assemblies.TryGetValue(assembly, out var known))
            return known;
        // The basic types are really in an assembly that no project refers to. This one names them all.
        var name = assembly == typeof(object).Assembly ? Assembly.Load("System.Runtime").GetName() : assembly.GetName();
        // What a program uses of .NET is there since this version, and any later one takes its place. So a program does
        // not depend on the .NET that it was made with.
        if (Path.GetDirectoryName(assembly.Location) == Path.GetDirectoryName(typeof(object).Assembly.Location))
            name.Version = OldestDotnet;
        var token = name.GetPublicKeyToken() is { Length: > 0 } key ? rows.GetOrAddBlob(key) : default;
        return assemblies[assembly] = rows.AddAssemblyReference(
            rows.GetOrAddString(name.Name!),
            name.Version!,
            default,
            token,
            default,
            default
        );
    }

    public EntityHandle Type(Type type)
    {
        if (types.TryGetValue(type, out var known))
            return known;
        var scope = type.DeclaringType is { } around ? Type(around) : (EntityHandle)Reference(type.Assembly);
        var space = type.IsNested || type.Namespace is null ? default : rows.GetOrAddString(type.Namespace);
        return types[type] = rows.AddTypeReference(scope, space, rows.GetOrAddString(type.Name));
    }

    /// <summary>The methods with this name, without those that replace one of the class this one extends.</summary>
    static MethodInfo[] Named(Type owner, string name, int count) =>
        [
            .. owner
                .GetMethods(Any)
                .Where(item =>
                    item.Name == name
                    && (item.IsGenericMethod ? item.GetGenericArguments().Length : 0) == count
                    && (item.GetBaseDefinition().DeclaringType == item.DeclaringType || owner.IsSealed)
                ),
        ];

    /// <summary>The constructors that a program can call. A record also has a private one, which copies it.</summary>
    static ConstructorInfo[] Constructors(Type owner) =>
        [.. owner.GetConstructors(Any).Where(item => item.IsPublic || item.IsFamily)];

    static string Taken(MethodBase method) =>
        $"({string.Join(',', method.GetParameters().Select(item => Short(item.ParameterType)))})";

    static string Short(Type type) =>
        type.IsGenericType ? $"{type.Name}[{string.Join(',', type.GetGenericArguments().Select(Short))}]" : type.Name;

    /// <summary>What a method is called in the text of a program. One that shares its name has the types it takes after
    /// it.</summary>
    public static string Name(MethodInfo method)
    {
        var count = method.IsGenericMethod ? method.GetGenericArguments().Length : 0;
        var same = Named(method.DeclaringType!, method.Name, count);
        if (same.Length == 1)
            return method.Name;
        var taken = Taken(method);
        return same.Count(item => Taken(item) == taken) == 1
            ? method.Name + taken
            : throw new InvalidDataException($"{method.DeclaringType} has several methods {method.Name}{taken}.");
    }

    public MemberInfo Member(Type owner, string name, int count)
    {
        if (owner.GetField(name, Any) is { } field)
            return field;
        var open = name.IndexOf('(');
        var plain = open < 0 ? name : name[..open];
        MethodBase[] all = plain == ".ctor" ? Constructors(owner) : Named(owner, plain, count);
        if (open >= 0)
            all = [.. all.Where(item => Taken(item) == name[open..])];
        return all.Length == 1 ? all[0] : throw new InvalidDataException($"{owner} has {all.Length} methods {name}.");
    }

    public void Signature(BlobBuilder to, MemberInfo member)
    {
        switch (member)
        {
            case FieldInfo field:
                to.WriteByte(0x06);
                Encode(to, field.FieldType);
                break;
            case MethodBase method:
                var isGeneric = method.IsGenericMethod;
                to.WriteByte((byte)((method.IsStatic ? 0 : 0x20) | (isGeneric ? 0x10 : 0)));
                if (isGeneric)
                    to.WriteCompressedInteger(method.GetGenericArguments().Length);
                var parameters = method.GetParameters();
                to.WriteCompressedInteger(parameters.Length);
                Encode(to, method is MethodInfo gives ? gives.ReturnType : typeof(void));
                foreach (var parameter in parameters)
                    Encode(to, parameter.ParameterType);
                break;
        }
    }

    void Encode(BlobBuilder to, Type type)
    {
        if (Basic.TryGetValue(type, out var basic))
            to.WriteByte(basic);
        else if (type.IsGenericParameter)
        {
            to.WriteByte(type.IsGenericMethodParameter ? (byte)0x1e : (byte)0x13);
            to.WriteCompressedInteger(type.GenericParameterPosition);
        }
        else if (type.IsSZArray)
        {
            to.WriteByte(0x1d);
            Encode(to, type.GetElementType()!);
        }
        else if (type.IsByRef)
        {
            to.WriteByte(0x10);
            Encode(to, type.GetElementType()!);
        }
        else
        {
            if (type.IsGenericType)
                to.WriteByte(0x15);
            Class(to, type.IsGenericType ? type.GetGenericTypeDefinition() : type);
            if (!type.IsGenericType)
                return;
            var given = type.GetGenericArguments();
            to.WriteCompressedInteger(given.Length);
            foreach (var item in given)
                Encode(to, item);
        }
    }

    public void Class(BlobBuilder to, Type type)
    {
        to.WriteByte(type.IsValueType ? (byte)0x11 : (byte)0x12);
        to.WriteCompressedInteger(CodedIndex.TypeDefOrRefOrSpec(Type(type)));
    }
}
