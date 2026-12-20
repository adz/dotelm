module Trial.IL

open System
open System.IO
open System.Reflection
open System.Reflection.Emit
open Trial.Core
open Trial.Lower

let generate name (m: Trial.Lower.Module) =
    let assembly = PersistedAssemblyBuilder(AssemblyName(name), typeof<obj>.Assembly)
    let modul = assembly.DefineDynamicModule(name)

    let publicClass =
        TypeAttributes.Public
        ||| TypeAttributes.Sealed
        ||| TypeAttributes.BeforeFieldInit

    let types =
        m.Classes
        |> List.map (fun c -> c.Name, modul.DefineType(c.Name, publicClass, typeof<obj>))
        |> Map.ofList

    let generics =
        m.Classes
        |> List.map (fun c ->
            c.Name,
            (if c.Parameters.IsEmpty then
                 []
             else
                 types[c.Name].DefineGenericParameters(List.toArray c.Parameters)
                 |> Array.toList
                 |> List.map (fun t -> t :> Type)))
        |> Map.ofList

    let context ps ts = Map.ofList (List.zip ps ts)

    let rec resolve env =
        function
        | I -> typeof<int64>
        | B -> typeof<bool>
        | V n -> Map.find n env
        | Named(n, []) -> types[n] :> Type
        | Named(n, ts) -> types[n].MakeGenericType(ts |> List.map (resolve env) |> List.toArray)
        | Fn(xs, r) ->
            let definition =
                match xs.Length with
                | 1 -> typedefof<Func<_, _>>
                | 2 -> typedefof<Func<_, _, _>>
                | _ -> failwith "delegate arity"

            definition.MakeGenericType(xs @ [ r ] |> List.map (resolve env) |> List.toArray)

    let fields =
        m.Classes
        |> List.map (fun c ->
            let env = context c.Parameters generics[c.Name]

            c.Name,
            (c.Fields
             |> List.map (fun (n, t) ->
                 n, types[c.Name].DefineField(n, resolve env t, FieldAttributes.Public ||| FieldAttributes.InitOnly))
             |> Map.ofList))
        |> Map.ofList

    let ctors =
        m.Classes
        |> List.map (fun c ->
            let env = context c.Parameters generics[c.Name]

            c.Name,
            types[c.Name]
                .DefineConstructor(
                    MethodAttributes.Public,
                    CallingConventions.Standard,
                    c.Fields |> List.map (snd >> resolve env) |> List.toArray
                ))
        |> Map.ofList

    let program =
        modul.DefineType("Program", TypeAttributes.Public ||| TypeAttributes.Abstract ||| TypeAttributes.Sealed)

    let defineMethod (owner: TypeBuilder) classEnv (m: Method) =
        let flags =
            MethodAttributes.Public
            ||| (if m.Instance then enum 0 else MethodAttributes.Static)

        let builder = owner.DefineMethod(m.Name, flags)

        let ps =
            if m.Parameters.IsEmpty then
                []
            else
                builder.DefineGenericParameters(List.toArray m.Parameters)
                |> Array.toList
                |> List.map (fun t -> t :> Type)

        let env =
            Map.fold (fun env n t -> Map.add n t env) classEnv (context m.Parameters ps)

        builder.SetReturnType(resolve env m.Result)
        builder.SetParameters(m.Args |> List.map (snd >> resolve env) |> List.toArray)
        builder, env

    let methods =
        m.Methods
        |> List.map (fun m -> m.Name, defineMethod program Map.empty m)
        |> Map.ofList

    let classMethods =
        m.Classes
        |> List.collect (fun c ->
            c.Methods
            |> List.map (fun m ->
                (c.Name, m.Name), defineMethod types[c.Name] (context c.Parameters generics[c.Name]) m))
        |> Map.ofList

    let fieldRef t n =
        let name =
            match t with
            | Named(n, _) -> n
            | _ -> failwith "field owner"

        let f = fields[name][n]

        fun env ->
            let owner = resolve env t

            if generics[name].IsEmpty then
                f :> FieldInfo
            else
                TypeBuilder.GetField(owner, f)

    let ctorRef env name ts =
        if ts = [] then
            ctors[name] :> ConstructorInfo
        else
            TypeBuilder.GetConstructor(resolve env (Named(name, ts)), ctors[name])

    let methodRef (owner: Type) (definition: MethodInfo) =
        try
            TypeBuilder.GetMethod(owner, definition)
        with :? ArgumentException ->
            owner.GetMethod(definition.Name)

    let delegateCtor (owner: Type) =
        let definition = owner.GetGenericTypeDefinition().GetConstructors()[0]

        try
            TypeBuilder.GetConstructor(owner, definition)
        with :? ArgumentException ->
            owner.GetConstructors()[0]

    for c in m.Classes do
        let il = ctors[c.Name].GetILGenerator()
        il.Emit(OpCodes.Ldarg_0)
        il.Emit(OpCodes.Call, typeof<obj>.GetConstructor(Type.EmptyTypes))

        c.Fields
        |> List.iteri (fun index (n, _) ->
            il.Emit(OpCodes.Ldarg_0)
            il.Emit(OpCodes.Ldarg, index + 1)
            il.Emit(OpCodes.Stfld, fields[c.Name][n]))

        il.Emit(OpCodes.Ret)

    let emit (m: Method) (builder: MethodBuilder, env) =
        let il = builder.GetILGenerator()

        let locals =
            m.Locals
            |> List.map (fun (n, t) -> n, il.DeclareLocal(resolve env t))
            |> Map.ofList

        let args =
            m.Args
            |> List.mapi (fun index (n, _) -> n, index + (if m.Instance then 1 else 0))
            |> Map.ofList

        let loop = il.DefineLabel()
        il.MarkLabel(loop)

        let rec expr (v: Value) =
            match v.Op with
            | Num n -> il.Emit(OpCodes.Ldc_I8, n)
            | Boolean b -> il.Emit(if b then OpCodes.Ldc_I4_1 else OpCodes.Ldc_I4_0)
            | Local "self" -> il.Emit(OpCodes.Ldarg_0)
            | Local n ->
                match Map.tryFind n locals with
                | Some l -> il.Emit(OpCodes.Ldloc, l)
                | None -> il.Emit(OpCodes.Ldarg, args[n])
            | Default ->
                let t = resolve env v.Ty

                if t.IsValueType || t.IsGenericParameter then
                    let l = il.DeclareLocal(t)
                    il.Emit(OpCodes.Ldloca, l)
                    il.Emit(OpCodes.Initobj, t)
                    il.Emit(OpCodes.Ldloc, l)
                else
                    il.Emit(OpCodes.Ldnull)
            | Binary(s, a, b) ->
                expr a
                expr b

                match s with
                | "+" -> il.Emit(OpCodes.Add_Ovf)
                | "-" -> il.Emit(OpCodes.Sub_Ovf)
                | "*" -> il.Emit(OpCodes.Mul_Ovf)
                | "%" -> il.Emit(OpCodes.Rem)
                | "==" -> il.Emit(OpCodes.Ceq)
                | "<" -> il.Emit(OpCodes.Clt)
                | ">" -> il.Emit(OpCodes.Cgt)
                | "!=" ->
                    il.Emit(OpCodes.Ceq)
                    il.Emit(OpCodes.Ldc_I4_0)
                    il.Emit(OpCodes.Ceq)
                | "<=" ->
                    il.Emit(OpCodes.Cgt)
                    il.Emit(OpCodes.Ldc_I4_0)
                    il.Emit(OpCodes.Ceq)
                | ">=" ->
                    il.Emit(OpCodes.Clt)
                    il.Emit(OpCodes.Ldc_I4_0)
                    il.Emit(OpCodes.Ceq)
                | _ -> failwith s
            | Invoke(n, ts, xs) ->
                List.iter expr xs
                let method = fst methods[n]

                let target =
                    if ts = [] then
                        method :> MethodInfo
                    else
                        method.MakeGenericMethod(ts |> List.map (resolve env) |> List.toArray)

                il.Emit(OpCodes.Call, target)
            | Apply(f, xs) ->
                expr f
                List.iter expr xs
                let t = resolve env f.Ty
                il.Emit(OpCodes.Callvirt, methodRef t (t.GetGenericTypeDefinition().GetMethod("Invoke")))
            | New(n, ts, xs) ->
                List.iter expr xs
                il.Emit(OpCodes.Newobj, ctorRef env n ts)
            | Get(x, n) ->
                expr x
                il.Emit(OpCodes.Ldfld, fieldRef x.Ty n env)
            | Closure(n, ts, xs) ->
                List.iter expr xs
                il.Emit(OpCodes.Newobj, ctorRef env n ts)
                let target = fst classMethods[(n, "Invoke")]

                let target =
                    if ts = [] then
                        target :> MethodInfo
                    else
                        TypeBuilder.GetMethod(resolve env (Named(n, ts)), target)

                il.Emit(OpCodes.Ldftn, target)
                il.Emit(OpCodes.Newobj, delegateCtor (resolve env v.Ty))

        let rec code statements =
            for statement in statements do
                match statement with
                | Set(n, v) ->
                    expr v
                    il.Emit(OpCodes.Stloc, locals[n])
                | Return v ->
                    expr v
                    il.Emit(OpCodes.Ret)
                | Recur xs ->
                    List.zip m.Args xs
                    |> List.iter (fun ((n, _), v) ->
                        expr v
                        il.Emit(OpCodes.Starg, args[n]))

                    il.Emit(OpCodes.Br, loop)
                | Branch(v, a, b) ->
                    let other = il.DefineLabel()
                    let doneLabel = il.DefineLabel()
                    expr v
                    il.Emit(OpCodes.Brfalse, other)
                    code a
                    il.Emit(OpCodes.Br, doneLabel)
                    il.MarkLabel(other)
                    code b
                    il.MarkLabel(doneLabel)
                | Switch(v, bs, d) ->
                    // The fixture tags are dense; use the same jump table as C#.
                    let labels = bs |> List.map (fun _ -> il.DefineLabel())
                    let doneLabel = il.DefineLabel()
                    let defaultLabel = il.DefineLabel()
                    let maximum = bs |> List.map fst |> List.max

                    if bs |> List.exists (fun (n, _) -> n < 0L) then
                        failwith "negative trial tag"

                    let table = Array.create (int maximum + 1) defaultLabel
                    List.zip labels bs |> List.iter (fun (label, (n, _)) -> table[int n] <- label)
                    let tag = il.DeclareLocal(typeof<int64>)
                    expr v
                    il.Emit(OpCodes.Stloc, tag)
                    il.Emit(OpCodes.Ldloc, tag)
                    il.Emit(OpCodes.Ldc_I8, maximum)
                    il.Emit(OpCodes.Bgt_Un, defaultLabel)
                    il.Emit(OpCodes.Ldloc, tag)
                    il.Emit(OpCodes.Conv_I4)
                    il.Emit(OpCodes.Switch, table)
                    il.MarkLabel(defaultLabel)
                    code d
                    il.Emit(OpCodes.Br, doneLabel)

                    List.zip labels bs
                    |> List.iter (fun (label, (_, b)) ->
                        il.MarkLabel(label)
                        code b
                        il.Emit(OpCodes.Br, doneLabel))

                    il.MarkLabel(doneLabel)

        code m.Code
        // A branch to the end is unreachable, but must target an instruction.
        il.Emit(OpCodes.Ldnull)
        il.Emit(OpCodes.Throw)

    for m in m.Methods do
        emit m methods[m.Name]

    for c in m.Classes do
        for m in c.Methods do
            emit m classMethods[(c.Name, m.Name)]

    for c in m.Classes do
        types[c.Name].CreateType() |> ignore

    program.CreateType() |> ignore
    use stream = new MemoryStream()
    assembly.Save(stream)
    let bytes = stream.ToArray()
    // PersistedAssemblyBuilder chooses a fresh MVID. Canonicalise that and the PE timestamp
    // so repeated core produces identical trial assemblies, without changing any instructions.
    use reader =
        new System.Reflection.PortableExecutable.PEReader(new MemoryStream(bytes))

    let metadata =
        System.Reflection.Metadata.PEReaderExtensions.GetMetadataReader(reader)

    let guid = metadata.GetGuid(metadata.GetModuleDefinition().Mvid).ToByteArray()
    let offset = bytes.AsSpan().IndexOf(guid.AsSpan())

    if offset < 0 then
        failwith "MVID not found"

    Array.Clear(bytes, offset, 16)
    Array.Clear(bytes, reader.PEHeaders.CoffHeaderStartOffset + 4, 4)
    let hash = System.Security.Cryptography.SHA256.HashData(bytes)
    Array.Copy(hash, 0, bytes, offset, 16)
    bytes
