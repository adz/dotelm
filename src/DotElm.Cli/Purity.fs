/// Read a .NET method without running it. Unread code and unresolved aliases are not evidence of purity.
module DotElm.Cli.Purity

open System
open System.Collections.Generic
open System.Reflection
open System.Reflection.Emit
open System.Runtime.CompilerServices
open DotElm.Cli.Instructions

[<RequireQualifiedAccess>]
type Answer =
    | Pure
    | NotPure of path: string list * reason: string
    | NotKnown of path: string list * reason: string

let internal notPureCode = "B002"
let internal notKnownCode = "B003"
let internal describe path why = String.concat " → " path + $": {why}"

let private uses (methods: string list) name = List.contains name methods

let private effect (method: MethodBase) =
    let owner, name = method.DeclaringType, method.Name
    if method.Attributes.HasFlag MethodAttributes.PinvokeImpl && method.Module.Assembly <> typeof<obj>.Assembly then
        Some "calls native code"
    elif method.GetMethodImplementationFlags().HasFlag MethodImplAttributes.Synchronized then Some "uses a thread lock"
    elif owner = typeof<IO.File> || owner = typeof<IO.Directory> then Some "uses files"
    elif owner = typeof<IO.FileStream> && method.IsConstructor then Some "opens a file"
    elif owner = typeof<Net.Http.HttpClient> && (name.StartsWith "Get" || name.StartsWith "Send"
                                                || name.StartsWith "Post" || name.StartsWith "Put"
                                                || name.StartsWith "Delete" || name.StartsWith "Patch") then
        Some "uses the network"
    elif owner = typeof<Net.Sockets.Socket>
         && uses [ "Connect"; "ConnectAsync"; "Send"; "SendAsync"; "Receive"; "ReceiveAsync"
                   "Bind"; "Listen"; "Accept"; "AcceptAsync" ] name then Some "uses the network"
    elif (owner = typeof<DateTime> || owner = typeof<DateTimeOffset>)
         && uses [ "get_Now"; "get_UtcNow"; "get_Today" ] name
         || owner = typeof<Diagnostics.Stopwatch> && name = "GetTimestamp"
         || owner = typeof<Environment> && name.StartsWith "get_TickCount" then Some "reads the clock"
    elif owner = typeof<Random> && (name = "get_Shared" || method.IsConstructor && method.GetParameters().Length = 0)
         || owner = typeof<Guid> && name = "NewGuid" then Some "uses chance"
    elif owner = typeof<Console> && not method.IsConstructor then Some "uses the console"
    elif owner = typeof<Environment> &&
         (name.Contains "EnvironmentVariable" || uses [
             "GetCommandLineArgs"; "GetFolderPath"; "Exit"; "FailFast"
             "get_CommandLine"; "get_CurrentDirectory"; "set_CurrentDirectory"
             "get_UserName"; "get_UserDomainName"; "get_MachineName"
             "get_ProcessId"; "get_ProcessPath"; "get_OSVersion"
         ] name) then
        Some "uses the process environment"
    elif owner = typeof<Globalization.CultureInfo>
         && (name.Contains "CurrentCulture" || name.Contains "CurrentUICulture")
         || owner = typeof<Globalization.NumberFormatInfo> && name = "get_CurrentInfo" then
        Some "uses the computer's language settings"
    elif owner = typeof<Threading.Thread> && uses [ "Start"; "Sleep"; "Yield"; "get_CurrentThread" ] name
         || owner = typeof<Threading.ThreadPool> && name.Contains "QueueUserWorkItem"
         || owner = typeof<Threading.Tasks.Task> && uses [ "Run"; "Start"; "Delay" ] name then Some "uses threads"
    else None

/// Read managed bodies unless they are intrinsic stubs or share code across types we cannot distinguish in IL.
let private isKnownPure (method: MethodBase) =
    let owner, name = method.DeclaringType, method.Name
    // Byref arithmetic does not access memory. Using the resulting address is a separate instruction.
    if owner = typeof<Unsafe> && name = "Add" then
        let parameters = method.GetParameters()
        parameters.Length = 2 && parameters[0].ParameterType.IsByRef && method.IsGenericMethod
    // The char specializations copy text. The other branch in their shared IL formats a type name.
    elif not (isNull owner) && owner.Assembly = typeof<obj>.Assembly && owner.IsGenericType && name = "ToString" then
        let kind = owner.GetGenericTypeDefinition().FullName
        uses [ "System.ReadOnlySpan`1"; "System.Span`1" ] kind && owner.GetGenericArguments() = [| typeof<char> |]
        && method.GetParameters().Length = 0
    // Immutable text intrinsics allocate storage or read a character with a bounds check, like array indexing.
    elif owner = typeof<string> && uses [ "FastAllocateString"; "get_Chars" ] name then
        let parameters = method.GetParameters()
        parameters.Length = 1 && parameters[0].ParameterType = typeof<int>
    elif owner = typeof<Math> || owner = typeof<MathF> then
        isNull (method.GetMethodBody()) && uses [
            "Acos"; "Acosh"; "Asin"; "Asinh"; "Atan"; "Atanh"; "Atan2"; "Cbrt"; "Ceiling"; "Cos"; "Cosh"
            "Exp"; "Floor"; "FusedMultiplyAdd"; "Log"; "Log2"; "Log10"; "Pow"; "Sin"; "SinCos"; "Sinh"; "Sqrt"
            "Tan"; "Tanh"; "Truncate"
        ] name
    else false

let private unread (method: MethodBase) =
    let owner = method.DeclaringType
    if not (isNull owner) && (owner = typeof<Type> || (owner.Namespace = "System.Reflection"
                                                     && owner.Assembly = typeof<obj>.Assembly)) then
        Some "uses reflection"
    elif not (isNull owner) && owner.Assembly = typeof<obj>.Assembly && owner.FullName = "System.SR"
         && method.Name = "GetResourceString" then
        Some "looks up a .NET resource; the message and its source depend on the runtime"
    elif owner = typeof<AppContext> && uses [ "GetData"; "TryGetSwitch" ] method.Name then
        Some "reads application-wide settings"
    elif method.Attributes.HasFlag MethodAttributes.PinvokeImpl then
        Some "calls a native runtime helper that is not listed"
    elif owner = typeof<Unsafe> || owner = typeof<RuntimeHelpers>
         || owner = typeof<Threading.Interlocked> || owner = typeof<Threading.Volatile> then
        Some "uses a runtime intrinsic whose behavior is not known from its IL"
    elif not (isNull owner) && owner.Assembly = typeof<AsyncTaskMethodBuilder>.Assembly
         && owner.Namespace = typeof<AsyncTaskMethodBuilder>.Namespace && owner.Name.StartsWith "Async"
         && uses [ "AwaitOnCompleted"; "AwaitUnsafeOnCompleted"; "SetException"; "SetResult" ] method.Name then
        Some "the async builder may schedule a continuation"
    elif not (isNull owner) && owner.IsGenericType && owner.GetGenericTypeDefinition() = typedefof<Lazy<_>>
         && method.Name = "get_Value" then
        Some "uses lazy state and may invoke a cached factory"
    else None

type private Value =
    | Unknown
    | Null
    | Text
    | Local of exact: Type option
    | Argument of Type option
    | MayBeArgument
    | StaticSlot of field: string
    | AddressOfMethod of MethodBase
    | Closure of MethodBase * receiver: Value

let private exact (kind: Type) =
    if not (kind.IsByRef || kind.IsPointer) && (kind.IsSealed || kind.IsValueType) then Some kind else None

let private supplied (method: MethodBase) =
    [ if not method.IsStatic then Argument(exact method.DeclaringType)
      for parameter in method.GetParameters() do Argument(exact parameter.ParameterType) ]

let private dispatch (method: MethodBase) receiver =
    if not method.IsVirtual || method.IsFinal || method.DeclaringType.IsSealed then Some method
    else
        match receiver, method with
        | (Local(Some kind) | Argument(Some kind)), (:? MethodInfo as wanted) when not kind.ContainsGenericParameters ->
            let definition (memberInfo: MethodInfo) =
                if memberInfo.IsGenericMethod then memberInfo.GetGenericMethodDefinition() else memberInfo
            let found =
                if method.DeclaringType.IsInterface then
                    let map = kind.GetInterfaceMap method.DeclaringType
                    map.InterfaceMethods
                    |> Array.tryFindIndex (fun candidate -> definition candidate = definition wanted)
                    |> Option.map (fun index -> map.TargetMethods[index])
                else
                    kind.GetMethods(BindingFlags.Instance ||| BindingFlags.Public ||| BindingFlags.NonPublic)
                    |> Array.tryFind (fun candidate ->
                        definition (candidate.GetBaseDefinition()) = definition (wanted.GetBaseDefinition()))
            found |> Option.map (fun target ->
                if target.IsGenericMethodDefinition then target.MakeGenericMethod(wanted.GetGenericArguments()) :> _
                else target :> MethodBase)
        | _ -> None

// Addresses into a fresh object's slots are local, but references read out of those slots can point anywhere.
let private slot = function
    | Local _ -> Local None
    | Argument _ -> Argument None
    | MayBeArgument -> MayBeArgument
    | StaticSlot field -> StaticSlot field
    | _ -> Unknown

let private contents = function
    | Argument _ -> Argument None
    | MayBeArgument -> MayBeArgument
    | _ -> Unknown

type private State = { Stack: Value list; Locals: Map<int, Value>; Arguments: Map<int, Value> }

type private Visit =
    | Follow of MethodBase * Value list
    | Effect of string
    | Unread of string
    | Unresolved of MethodBase * string

let private isTypeInitializer (method: MethodBase) = method.Name = ConstructorInfo.TypeConstructorName

let private initializes (kind: Type) tell =
    if not (isNull kind) && not (isNull kind.TypeInitializer) then tell (Follow(kind.TypeInitializer, []))

let private writing whereTo tell = function
    | Local _ -> ()
    | Argument _ | MayBeArgument -> tell (Effect $"writes {whereTo} supplied by the caller")
    | StaticSlot field -> tell (Effect $"writes static field {field}")
    | _ -> tell (Unread $"does not know who owns {whereTo} it writes")

let private call target isVirtual receiver arguments tell =
    if isVirtual && typeof<Delegate>.IsAssignableFrom (target: MethodBase).DeclaringType then
        match receiver with
        | Closure(method, self) when method.GetParameters().Length = List.length arguments ->
            tell (Follow(method, if method.IsStatic then arguments else self :: arguments))
        | _ -> tell (Unresolved(target, "calls a function value of unknown origin"))
    else
        match (if isVirtual then dispatch target receiver else Some target) with
        | Some method -> tell (Follow(method, if method.IsStatic then arguments else receiver :: arguments))
        | None -> tell (Unresolved(target, "target depends on an object of unknown class"))

let private popCount (code: OpCode) =
    match code.StackBehaviourPop with
    | StackBehaviour.Pop0 -> 0
    | StackBehaviour.Varpop -> invalidOp $"cannot read the stack for {code.Name}"
    | behavior -> (string behavior).Split('_').Length

let private index (instruction: Instruction) =
    let name = instruction.Code.Name
    if Char.IsAsciiDigit name[name.Length - 1] then int name[name.Length - 1] - int '0' else instruction.Token

let private fieldStep (caller: MethodBase) instruction take push tell =
    let field = fieldAt caller instruction.Token
    match instruction.Code.Name with
    | "stfld" -> take () |> ignore; take () |> writing "an object" tell
    | "ldfld" -> take () |> contents |> push
    | "ldflda" -> take () |> slot |> push
    | name ->
        if field.DeclaringType <> caller.DeclaringType then initializes field.DeclaringType tell
        let ownInitialization = isTypeInitializer caller && field.DeclaringType = caller.DeclaringType
        let label = $"{field.DeclaringType.Name}.{field.Name}"
        let immutable = field.FieldType.IsPrimitive || field.FieldType.IsEnum || field.FieldType = typeof<string>
        if name = "stsfld" then
            take () |> ignore
            // A readonly slot can be filled on first use, but the code that fills it must still be read.
            if not (ownInitialization && field.IsInitOnly) then tell (Effect $"writes static field {label}")
        else
            if field.IsDefined(typeof<ThreadStaticAttribute>, false) then
                tell (Effect $"reads thread-local static field {label}")
            elif name = "ldsflda" || not (field.IsInitOnly && immutable) then
                tell (Unread $"reads static field {label}, which can hold changing state")
            if name <> "ldsflda" then push Unknown
            elif ownInitialization && field.IsInitOnly then push (Local None)
            else push (StaticSlot label)

let private callStep caller instruction constrained take push tell =
    let target = methodAt caller instruction.Token
    let code = instruction.Code
    let arguments = [ for _ in target.GetParameters() -> take () ] |> List.rev
    let makes = code = OpCodes.Newobj
    let receiver =
        if makes then Local(Some target.DeclaringType)
        elif target.IsStatic then Unknown
        else take ()
    if makes && typeof<Delegate>.IsAssignableFrom target.DeclaringType then
        match arguments with
        | [ self; AddressOfMethod method ] -> push (Closure(method, self))
        | _ -> tell (Unread "makes a function value of unknown origin"); push Unknown
    else
        if makes && not target.DeclaringType.IsValueType then
            let finalizer = target.DeclaringType.GetMethod("Finalize", BindingFlags.Instance ||| BindingFlags.NonPublic)
            if not (isNull finalizer) && finalizer.DeclaringType <> typeof<obj> then
                tell (Follow(finalizer, [ receiver ]))
        let receiver =
            match constrained with
            | Some (kind: Type) when target.IsStatic -> Local(Some kind)
            | Some kind when kind.IsValueType ->
                match receiver with
                | Argument _ -> Argument(Some kind)
                | Local _ -> Local(Some kind)
                | MayBeArgument -> MayBeArgument
                | StaticSlot field -> StaticSlot field
                | _ -> Unknown
            | Some _ -> Unknown
            | None -> receiver
        call target (code = OpCodes.Callvirt || constrained.IsSome) receiver arguments tell
        if makes then push receiver
        elif not target.IsConstructor && (target :?> MethodInfo).ReturnType <> typeof<Void> then push Unknown

let private step caller instruction constrained cannotTrack tell (state: State) =
    let code = instruction.Code
    let mutable stack, locals, arguments = state.Stack, state.Locals, state.Arguments
    let take () = let value = List.head stack in stack <- List.tail stack; value
    let push value = stack <- value :: stack
    let drop count = for _ in 1..count do take () |> ignore
    let name = code.Name
    let at () = index instruction
    let read slots = push (Map.tryFind (at ()) slots |> Option.defaultValue Unknown)
    match name with
    | "dup" -> let value = take () in push value; push value
    | "ldloca" | "ldloca.s" | "ldarga" | "ldarga.s" -> push (Local None)
    | _ when name.StartsWith "ldloc" -> if cannotTrack "ldloca" (at ()) then push Unknown else read locals
    | _ when name.StartsWith "ldarg" -> if cannotTrack "ldarga" (at ()) then push Unknown else read arguments
    | _ when name.StartsWith "stloc" -> locals <- Map.add (at ()) (take ()) locals
    | "starg" | "starg.s" -> arguments <- Map.add (at ()) (take ()) arguments
    | "newarr" -> drop 1; push (Local(Some((typeAt caller instruction.Token).MakeArrayType())))
    | "box" ->
        drop 1
        let kind = typeAt caller instruction.Token
        push (if kind.IsValueType && isNull (Nullable.GetUnderlyingType kind) then Local(Some kind) else Unknown)
    | "ldnull" -> push Null
    | "ldstr" -> push Text
    | "castclass" -> ()
    | "isinst" -> push (if take () = Null then Null else Unknown)
    | "ldflda" | "ldfld" | "stfld" | "ldsfld" | "ldsflda" | "stsfld" -> fieldStep caller instruction take push tell
    | "ldelema" -> drop 1; take () |> slot |> push
    | _ when name.StartsWith "ldelem" -> drop 1; take () |> contents |> push
    | _ when name.StartsWith "ldind" || name = "ldobj" ->
        let address = take ()
        if address = Unknown then tell (Unread "reads through an address of unknown origin")
        push (contents address)
    | "localloc" -> drop 1; push Unknown; tell (Unread "uses stack storage whose initialization is unknown")
    | _ when name.StartsWith "stelem" -> drop 2; take () |> writing "an array" tell
    | _ when name.StartsWith "stind" || name = "stobj" || name = "cpobj" ->
        drop 1; take () |> writing "a location" tell
    | "initobj" -> take () |> writing "a location" tell
    | "initblk" | "cpblk" -> drop 2; take () |> writing "a location" tell
    | "unbox" -> take () |> slot |> push
    | "ldftn" -> push (AddressOfMethod(methodAt caller instruction.Token))
    | "ldvirtftn" ->
        let target = methodAt caller instruction.Token
        match dispatch target (take ()) with
        | Some method -> push (AddressOfMethod method)
        | None -> tell (Unresolved(target, "target depends on an object of unknown class")); push Unknown
    | "call" | "callvirt" | "newobj" -> callStep caller instruction constrained take push tell
    | "calli" | "jmp" -> tell (Unread $"uses an indirect jump ({name})"); stack <- []
    | "ret" | "throw" | "rethrow" | "endfinally" | "endfilter" | "leave" | "leave.s" -> stack <- []
    | _ ->
        drop (popCount code)
        for _ in 1..(if code.StackBehaviourPush = StackBehaviour.Push0 then 0 else 1) do push Unknown
    { Stack = stack; Locals = locals; Arguments = arguments }

let private merge first second =
    let join left right =
        if left = right then left
        else
            match left, right with
            | Local _, Local _ -> Local None
            | Argument _, Argument _ -> Argument None
            | (Argument _ | MayBeArgument), _ | _, (Argument _ | MayBeArgument) -> MayBeArgument
            | _ -> Unknown
    let slots left right =
        left |> Map.map (fun index value -> join value (Map.tryFind index right |> Option.defaultValue Unknown))
    { Stack = List.map2 join first.Stack second.Stack
      Locals = slots first.Locals second.Locals
      Arguments = slots first.Arguments second.Arguments }

let private takesBranch (instruction: Instruction) stack =
    let truth =
        match stack with
        | Null :: _ -> Some false
        | (Text | Local _ | Closure _) :: _ -> Some true
        | _ -> None
    match instruction.Code.Name with
    | "brtrue" | "brtrue.s" -> truth
    | "brfalse" | "brfalse.s" -> Option.map not truth
    | _ -> None

let private scan method values (body: MethodBody) tell =
    let instructions = decode (body.GetILAsByteArray()) |> List.toArray
    let indexes = instructions |> Array.mapi (fun index instruction -> instruction.Offset, index) |> dict
    let addressed =
        instructions |> Array.choose (fun instruction ->
            let name = instruction.Code.Name
            if name.StartsWith "ldloca" || name.StartsWith "ldarga" then Some(name.Split('.')[0], index instruction)
            else None) |> Set.ofArray
    let states = Dictionary<int, State>()
    let waiting = Queue<int>()
    let send offset state =
        match states.TryGetValue offset with
        | true, before ->
            let after = merge before state
            if after <> before then states[offset] <- after; waiting.Enqueue offset
        | _ -> states.Add(offset, state); waiting.Enqueue offset
    let arguments = values |> List.indexed |> Map.ofList
    let reassigned =
        instructions
        |> Array.choose (fun instruction ->
            if instruction.Code.Name.StartsWith "starg" then Some(index instruction) else None)
        |> Set.ofArray
    let stable = arguments |> Map.filter (fun index _ -> not (reassigned.Contains index))
    let empty = { Stack = []; Locals = Map.empty; Arguments = stable }
    send 0 { empty with Arguments = arguments }
    for clause in body.ExceptionHandlingClauses do
        let catches = clause.Flags = ExceptionHandlingClauseOptions.Clause
        let filters = clause.Flags = ExceptionHandlingClauseOptions.Filter
        send clause.HandlerOffset { empty with Stack = if catches || filters then [ Unknown ] else [] }
        if filters then send clause.FilterOffset { empty with Stack = [ Unknown ] }
    let unwinds = body.ExceptionHandlingClauses |> Seq.exists (fun clause ->
        clause.Flags = ExceptionHandlingClauseOptions.Finally || clause.Flags = ExceptionHandlingClauseOptions.Filter)
    while waiting.Count > 0 do
        let offset = waiting.Dequeue()
        let position = indexes[offset]
        let instruction = instructions[position]
        let constrained =
            if position > 0 && instructions[position - 1].Code = OpCodes.Constrained then
                Some(typeAt method instructions[position - 1].Token)
            else None
        let cannotTrack name index = addressed.Contains(name, index)
        let before = states[offset]
        let after = step method instruction constrained cannotTrack tell before
        let after = if unwinds && instruction.Code.Name.StartsWith "leave" then empty else after
        let taken = takesBranch instruction before.Stack
        if taken <> Some false then
            for destination in instruction.Destinations do send destination after
        let hasNext = position + 1 < instructions.Length && taken <> Some true
        let isIndirect = instruction.Code = OpCodes.Jmp || instruction.Code = OpCodes.Calli
        match instruction.Code.FlowControl with
        | FlowControl.Branch | FlowControl.Return | FlowControl.Throw -> ()
        | _ when hasNext && not isIndirect -> send instructions[position + 1].Offset after
        | _ -> ()

let private look (method: MethodBase) values tell =
    match moduleInitializer method.Module with
    | Ok(Some start) when start <> method -> tell (Follow(start, []))
    | Error why -> tell (Unread why)
    | _ -> ()
    if not (isTypeInitializer method) then initializes method.DeclaringType tell
    match effect method with
    | Some why -> tell (Effect why)
    | None when isKnownPure method -> ()
    | None ->
        match unread method with
        | Some why -> tell (Unread why)
        | None ->
            let machine =
                method.GetCustomAttributesData()
                |> Seq.tryFind (fun attribute -> attribute.AttributeType = typeof<AsyncStateMachineAttribute>)
            match machine with
            | Some attribute ->
                tell (Unread "starts an async state machine; its scheduling is not known")
                let kind = attribute.ConstructorArguments[0].Value :?> Type
                let moveNext = kind.GetInterfaceMap(typeof<IAsyncStateMachine>).TargetMethods
                moveNext |> Array.tryFind (fun target -> target.Name.EndsWith "MoveNext")
                |> Option.iter (fun target -> tell (Follow(target, [ Local(Some target.DeclaringType) ])))
            | None ->
                match method.GetMethodBody() with
                | null -> tell (Unread "has no .NET code to read")
                | body -> scan method values body tell

/// The shortest path to an effect takes precedence over the shortest path to unread code.
let inspect (method: MethodBase) =
    let waiting = Queue<MethodBase * Value list * string list>()
    let seen = HashSet<MethodBase * Value list>()
    let enqueue target values path =
        if seen.Add(target, values) then waiting.Enqueue(target, values, path)
    let mutable effect = None
    let mutable unknown = None
    let remember path why =
        if unknown |> Option.forall (fun (before, _) -> List.length path < List.length before) then
            unknown <- Some(path, why)
    let cannotRead path (problem: exn) =
        remember path $"could not read .NET code ({problem.GetType().Name})"
    try
        let target = if method.IsVirtual then dispatch method (Argument(exact method.DeclaringType)) else Some method
        match target with
        | Some target -> enqueue target (supplied target) []
        | None -> remember [ nameOf method ] "target depends on an object of unknown class"
    with
    | :? OutOfMemoryException -> reraise ()
    | problem -> cannotRead [ nameOf method ] problem
    let mutable examined = 0
    while effect.IsNone && waiting.Count > 0 && examined < 1000 do
        examined <- examined + 1
        let current, values, callers = waiting.Dequeue()
        let path = nameOf current :: callers
        let tell = function
            | Follow(next, values) -> enqueue next values path
            | Effect why -> if effect.IsNone then effect <- Some(path, why)
            | Unread why -> remember path why
            | Unresolved(target, why) -> remember (nameOf target :: path) why
        try look current values tell
        with
        | :? OutOfMemoryException -> reraise ()
        | problem -> cannotRead path problem
    if waiting.Count > 0 && effect.IsNone then
        let next, _, callers = waiting.Peek()
        remember (nameOf next :: callers) "calls more methods than can be read"
    match effect, unknown with
    | Some(path, why), _ -> Answer.NotPure(List.rev path, why)
    | None, Some(path, why) -> Answer.NotKnown(List.rev path, why)
    | _ -> Answer.Pure
