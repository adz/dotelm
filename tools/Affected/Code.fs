/// Everything that the code of a test can reach, from the built assemblies, as one fingerprint.
/// Whatever is unsure counts as reached: a test may run for nothing, but may not be left out wrongly.
module Affected.Code

open System
open System.Collections.Generic
open System.IO
open System.Security.Cryptography
open System.Text
open System.Text.RegularExpressions
open Mono.Cecil

/// F# puts the line of a function in the names it makes up. A line that moved is not a change.
let private withoutLines (text: string) = Regex.Replace(text, @"@\d+(-\d+)?| at line \d+", "@")

let private hash (text: string) = SHA256.HashData(Encoding.UTF8.GetBytes text)

type Reached = {
    /// The same number means the same code.
    Fingerprint: string
    /// The tests' own code can start another program.
    Starts: bool
    /// The texts in the tests' own code, such as names of files.
    TestTexts: HashSet<string>
    /// The texts in all code that is reached.
    Texts: HashSet<string>
    Methods: int
}

/// `own` are the assemblies that are looked into. What they use of others is by name.
/// `answers` say which function a process of the tool runs when it is started with a text: the text, type and function.
/// `commands` say the same of what someone writes after the tool's name. `dispatch` is the function that looks at that,
/// with its type.
type Program
    (
        own: string list,
        answers: (string * string * string) list,
        dispatch: string * string,
        commands: (string * string * string) list
    ) =
    let resolver = new DefaultAssemblyResolver()
    do
        for folder in own |> List.map Path.GetDirectoryName |> List.distinct do
            resolver.AddSearchDirectory folder
    let assemblies =
        own
        |> List.map (fun path -> AssemblyDefinition.ReadAssembly(path, ReaderParameters(AssemblyResolver = resolver)))
    let types = [
        for assembly in assemblies do
            yield! assembly.MainModule.GetTypes()
    ]
    let byName = Dictionary<string, ResizeArray<TypeDefinition>>()
    do
        for item in types do
            match byName.TryGetValue item.FullName with
            | true, found -> found.Add item
            | _ -> byName[item.FullName] <- ResizeArray [ item ]
    let find (reference: TypeReference) : TypeDefinition seq =
        if isNull reference then
            Seq.empty
        else
            match byName.TryGetValue(reference.GetElementType().FullName) with
            | true, found -> found
            | _ -> Seq.empty

    /// The types of a reference, also those between angle brackets.
    let rec named (reference: TypeReference) : TypeReference seq = seq {
        if not (isNull reference) then
            match reference with
            | :? GenericInstanceType as generic ->
                yield generic.ElementType
                for argument in generic.GenericArguments do
                    yield! named argument
            | :? TypeSpecification as other -> yield! named other.ElementType
            | plain -> yield plain
    }

    let content (code: MethodDefinition) =
        let text = StringBuilder(withoutLines code.FullName)
        if code.HasBody then
            for variable in code.Body.Variables do
                text.Append('|').Append(withoutLines variable.VariableType.FullName) |> ignore
            // Not the offsets, which differ with the size of a number.
            let places = code.Body.Instructions |> Seq.mapi (fun index item -> item, index) |> dict
            /// "No pattern matched" names the line and the column, and those that only moved are not a change.
            let isPlace (item: Cil.Instruction) =
                let rec raises steps (item: Cil.Instruction) =
                    steps > 0
                    && not (isNull item)
                    && (match item.Operand with
                        | :? MethodReference as made -> made.DeclaringType.Name = "MatchFailureException"
                        | _ -> item.OpCode.Name.StartsWith "ldc.i4" && raises (steps - 1) item.Next)
                item.OpCode.Name.StartsWith "ldc.i4" && raises 3 item
            for item in code.Body.Instructions do
                let operand =
                    match item.Operand with
                    | _ when isPlace item -> "place"
                    | null -> ""
                    | :? Cil.Instruction as target -> string (places[target])
                    | :? (Cil.Instruction array) as targets ->
                        targets |> Array.map (fun target -> string places[target]) |> String.concat ","
                    | other -> withoutLines (other.ToString())
                let name = if isPlace item then "" else item.OpCode.Name
                text.Append('|').Append(name).Append(' ').Append(operand) |> ignore
            for handler in code.Body.ExceptionHandlers do
                text.Append('|').Append(handler.HandlerType).Append(handler.CatchType) |> ignore
        text.ToString()

    // Methods and types are numbered, and what each leads to is found once.
    let numbers = Dictionary<obj, int>(HashIdentity.Reference)
    let next = ResizeArray<int array>()
    let own = ResizeArray<UInt128>()
    let said = ResizeArray<string list>()
    let ofTests = ResizeArray<bool>()
    let launches = ResizeArray<bool>()
    let number (item: obj) =
        match numbers.TryGetValue item with
        | true, found -> found
        | _ ->
            let made = next.Count
            numbers[item] <- made
            next.Add null
            own.Add UInt128.Zero
            said.Add []
            ofTests.Add false
            launches.Add false
            made

    let ofTypes (references: TypeReference seq) =
        references |> Seq.collect named |> Seq.collect find |> Seq.map (fun item -> number item)

    /// What F# runs to give the values of a module, which nothing else calls by name.
    let startsUp (code: MethodDefinition) =
        code.DeclaringType.FullName.Contains "<StartupCode$" || code.Name.StartsWith "staticInitialization@"

    let afterType (item: TypeDefinition) = seq {
        // Whoever has a value of a type may call what others know only by the name of a base or an interface.
        for code in item.Methods do
            if code.IsVirtual || (code.IsConstructor && code.IsStatic) || startsUp code then number code
        yield! ofTypes [ item.BaseType ]
        yield! item.Interfaces |> Seq.map _.InterfaceType |> ofTypes
    }

    let afterMethod (code: MethodDefinition) = seq {
        number code.DeclaringType
        yield! ofTypes [ code.ReturnType ]
        yield! code.Parameters |> Seq.map _.ParameterType |> ofTypes
        if code.HasBody then
            yield! code.Body.Variables |> Seq.map _.VariableType |> ofTypes
            for item in code.Body.Instructions do
                match item.Operand with
                | :? MethodReference as target ->
                    yield! ofTypes [ target.DeclaringType ]
                    match target with
                    | :? GenericInstanceMethod as generic -> yield! ofTypes generic.GenericArguments
                    | _ -> ()
                    // Overloads are taken together, which is simpler than telling them apart.
                    for home in named target.DeclaringType |> Seq.truncate 1 |> Seq.collect find do
                        for other in home.Methods do
                            if other.Name = target.Name then number other
                | :? FieldReference as field -> yield! ofTypes [ field.DeclaringType; field.FieldType ]
                | :? TypeReference as reference -> yield! ofTypes [ reference ]
                | _ -> ()
    }

    let startsProgram (item: Cil.Instruction) =
        match item.Operand with
        | :? MemberReference as used when not (isNull used.DeclaringType) ->
            let home = used.DeclaringType.FullName
            home.StartsWith "System.Diagnostics.Process" || home.StartsWith "Axial.Process."
        | _ -> false

    let short (text: string) = BitConverter.ToUInt128(ReadOnlySpan(hash text, 0, 16))
    do
        for item in types do
            let place = number item
            let fields = item.Fields |> Seq.map (fun field -> withoutLines field.FullName) |> String.concat "|"
            next[place] <- afterType item |> Seq.distinct |> Array.ofSeq
            own[place] <- short (withoutLines item.FullName + "|" + fields)
            for code in item.Methods do
                let place = number code
                next[place] <- afterMethod code |> Seq.distinct |> Array.ofSeq
                own[place] <- short (content code)
                ofTests[place] <- item.Module.Assembly.Name.Name.EndsWith ".Tests"
                if code.HasBody then
                    launches[place] <- ofTests[place] && code.Body.Instructions |> Seq.exists startsProgram
                    said[place] <- [
                        for item in code.Body.Instructions do
                            match item.Operand with
                            | :? string as text -> text
                            | _ -> ()
                    ]

        for text, home, name in answers do
            let functions = byName[home] |> Seq.collect _.Methods |> Seq.filter (fun code -> code.Name = name)
            for place in 0 .. said.Count - 1 do
                if List.contains text said[place] then
                    next[place] <- Array.append next[place] [| for code in functions -> number code |]

    /// The commands for which the dispatch goes from one place to another.
    let commandsOf = Dictionary<struct (int * int), string list>()
    do
        let home, name = dispatch
        let isDispatch (code: MethodDefinition) =
            code.DeclaringType.FullName = home && code.Name = name
            || code.DeclaringType.FullName.StartsWith $"{home}/{name}@"
        let places = [
            for item in types do
                for code in item.Methods |> Seq.filter isDispatch do
                    number code
        ]
        for command, home, name in commands do
            let steps = [
                for code in byName[home] |> Seq.collect _.Methods |> Seq.filter (fun code -> code.Name = name) do
                    for place in places do
                        if Array.contains (number code) next[place] then struct (place, number code)
            ]
            if steps.IsEmpty then
                failwith $"{command} is not answered by {home}.{name} any more: correct tools/Affected."
            for step in steps do
                commandsOf[step] <- command :: (if commandsOf.ContainsKey step then commandsOf[step] else [])

    let reached (starts: MethodDefinition seq) (whole: TypeDefinition seq) (isNamed: string -> bool) : Reached =
        let seen, waiting = Array.zeroCreate<bool> next.Count, Stack<int>()
        let inTests, everywhere = HashSet<string>(), HashSet<string>()
        let mutable started = false
        let mutable sum, count = UInt128.Zero, 0
        let reach place =
            if not seen[place] then
                seen[place] <- true
                waiting.Push place
        for item in whole do
            reach (number item)
            for code in item.Methods do
                reach (number code)
        for code in starts do
            reach (number code)
        while waiting.Count > 0 do
            let place = waiting.Pop()
            // The order in which they are found must not matter.
            sum <- sum + own[place]
            count <- count + 1
            started <- started || launches[place]
            if ofTests[place] then inTests.UnionWith said[place]
            everywhere.UnionWith said[place]
            for after in next[place] do
                match commandsOf.TryGetValue(struct (place, after)) with
                | true, commands when not (List.exists isNamed commands) -> ()
                | _ -> reach after
        { Fingerprint = sum.ToString "x32"; Starts = started; TestTexts = inTests; Texts = everywhere; Methods = count }

    member _.Types = types

    /// `whole` are types of which every method counts.
    member _.From starts whole = reached starts whole (fun _ -> true)

    /// The same with the tool, which these start. What answers only commands that are not named is left out. When it
    /// starts, the tool works out the values of every module. A mistake in those shows in the tests that reach them.
    member _.Starting (starts: MethodDefinition seq) (tool: TypeDefinition list) isNamed =
        let begins = tool |> Seq.collect _.Methods |> Seq.filter (fun code -> code.Name = "main")
        reached (Seq.append starts begins) [] isNamed
