/// Public effects are evidence at the boundary, not in the framework's own implementation.
module internal DotElm.Cli.PurityEffects

open System
open System.Globalization
open System.IO
open System.Reflection
open System.Runtime.CompilerServices
open System.Runtime.InteropServices

let private core = typeof<obj>.Assembly
let private fsharp = typeof<int list>.Assembly.GetName()
/// What dotelm brings to every library: how it counts the depth of a call, say, is no act of the library.
let private dotelm = [
    typeof<DotElm.ElmFault>.Assembly
    typeof<DotElm.Core.Failure>.Assembly
    typeof<DotElm.Core.Task<_, _>>.Assembly
    typeof<Axial.Flow<_, _, _>>.Assembly
]
let private shared =
    RuntimeEnvironment.GetRuntimeDirectory()
    |> Path.TrimEndingDirectorySeparator
    |> Path.GetDirectoryName
    |> Path.GetDirectoryName
    |> Option.ofObj
    |> Option.filter (fun path -> Path.GetFileName path = "shared")

let private frameworks = ConditionalWeakTable<Assembly, StrongBox<bool>>()

let isSharedPath path =
    not (String.IsNullOrEmpty path)
    && shared
       |> Option.exists (fun root ->
           match Path.GetRelativePath(root, path).Split(Path.DirectorySeparatorChar) with
           | [| family; version; _ |] -> family <> ".." && fst (Version.TryParse(version.Split('-')[0]))
           | _ -> false)

let isFramework (assembly: Assembly) =
    frameworks
        .GetValue(
            assembly,
            fun part ->
                let name = part.GetName()
                let isFSharp = name.Name = fsharp.Name && name.GetPublicKeyToken() = fsharp.GetPublicKeyToken()
                StrongBox(
                    part = core
                    || isFSharp
                    || List.contains part dotelm
                    || (not part.IsDynamic && isSharedPath part.Location)
                )
        )
        .Value

type Argument =
    | Other
    | Caller
    | Null
    | Constant of int
    | Literal of string

type private Call = { Method: MethodBase; Arguments: Argument list; Parameters: Type array }

let private memberOf owners names call =
    List.contains call.Method.DeclaringType owners && List.contains call.Method.Name names

let private memberAt kind names = memberOf [ kind ] names
let private anyMember kind call = call.Method.DeclaringType = kind && not call.Method.IsConstructor
let private numberTypes = [
    typeof<sbyte>
    typeof<byte>
    typeof<int16>
    typeof<uint16>
    typeof<int>
    typeof<uint32>
    typeof<int64>
    typeof<uint64>
    typeof<nativeint>
    typeof<unativeint>
    typeof<Int128>
    typeof<UInt128>
    typeof<Half>
    typeof<single>
    typeof<double>
    typeof<decimal>
    typeof<Numerics.BigInteger>
]
let private dates = [ typeof<DateTime>; typeof<DateTimeOffset>; typeof<DateOnly>; typeof<TimeOnly> ]
let private missing call kind =
    match call.Parameters |> Array.tryFindIndex ((=) kind) with
    | None -> true
    | Some index -> List.tryItem index call.Arguments = Some Null

let private unsigned = [
    typeof<byte>
    typeof<uint16>
    typeof<uint32>
    typeof<uint64>
    typeof<unativeint>
    typeof<UInt128>
]
let private signed = [ typeof<sbyte>; typeof<int16>; typeof<int>; typeof<int64>; typeof<nativeint>; typeof<Int128> ]

/// Texts that are the same in every language: digits that can have no sign, and the formats that .NET fixes itself.
let private isFixedText call =
    let owner = call.Method.DeclaringType
    let digits (letters: string) (format: string) =
        format <> "" && letters.Contains format[0] && format[1..] |> Seq.forall Char.IsAsciiDigit
    call.Method.Name = "ToString"
    && not call.Method.IsStatic
    && (call.Parameters |> Array.forall (fun kind -> kind = typeof<string> || kind = typeof<IFormatProvider>))
    && match call.Parameters |> Array.tryFindIndex ((=) typeof<string>) with
       | None -> List.contains owner unsigned
       | Some index ->
           match List.tryItem index call.Arguments with
           | Some Null -> List.contains owner unsigned
           | Some(Literal format) ->
               List.contains owner dates && List.contains format [ "o"; "O"; "r"; "R"; "s"; "u" ]
               || List.contains owner (unsigned @ signed) && digits "XxBb" format
               || List.contains owner unsigned && digits "Dd" format
           | _ -> false

let private currentNumberOrDate call =
    memberOf (numberTypes @ dates) [ "Parse"; "TryParse"; "ParseExact"; "TryParseExact"; "ToString"; "TryFormat" ] call
    && missing call typeof<IFormatProvider>
    && not (isFixedText call)

let private currentLetter call = memberAt typeof<char> [ "ToUpper"; "ToLower" ] call && missing call typeof<CultureInfo>

let private currentText call =
    if
        not (
            memberAt
                typeof<string>
                [
                    "Compare"
                    "CompareTo"
                    "Equals"
                    "StartsWith"
                    "EndsWith"
                    "Contains"
                    "IndexOf"
                    "LastIndexOf"
                    "ToUpper"
                    "ToLower"
                    "Replace"
                ]
                call
        )
    then
        false
    else
        match call.Parameters |> Array.tryFindIndex ((=) typeof<StringComparison>) with
        | Some index ->
            match List.tryItem index call.Arguments with
            | Some(Constant 0 | Constant 1 | Caller) -> true
            | _ -> false
        | None when not (missing call typeof<CultureInfo>) -> false
        | None ->
            match call.Method.Name with
            | "Compare"
            | "CompareTo"
            | "ToUpper"
            | "ToLower" -> true
            | "StartsWith"
            | "EndsWith"
            | "IndexOf"
            | "LastIndexOf" -> call.Parameters[0] = typeof<string>
            | "Replace" -> Array.contains typeof<CultureInfo> call.Parameters
            | _ -> false

let private table: (string * (Call -> bool) list) list = [
    "calls native code",
    [
        fun call ->
            call.Method.Attributes.HasFlag MethodAttributes.PinvokeImpl && not (isFramework call.Method.Module.Assembly)
    ]
    "uses a thread lock",
    [
        fun call -> call.Method.GetMethodImplementationFlags().HasFlag MethodImplAttributes.Synchronized
    ]
    "uses files",
    [
        anyMember typeof<File>
        anyMember typeof<Directory>
        memberOf [ typeof<FileInfo>; typeof<DirectoryInfo>; typeof<FileStream> ] [ ".ctor" ]
        memberAt typeof<FileSystemInfo> [
            "get_Exists"
            "get_Attributes"
            "set_Attributes"
            "get_CreationTime"
            "get_CreationTimeUtc"
            "get_LastAccessTime"
            "get_LastAccessTimeUtc"
            "get_LastWriteTime"
            "get_LastWriteTimeUtc"
            "Delete"
            "Refresh"
            "ResolveLinkTarget"
        ]
        memberAt typeof<FileInfo> [ "get_Length"; "Open"; "OpenRead"; "OpenWrite"; "MoveTo"; "CopyTo" ]
        memberAt typeof<DirectoryInfo> [
            "Create"
            "CreateSubdirectory"
            "MoveTo"
            "GetFiles"
            "GetDirectories"
            "GetFileSystemInfos"
            "EnumerateFiles"
            "EnumerateDirectories"
            "EnumerateFileSystemInfos"
        ]
        fun call ->
            memberOf [ typeof<StreamReader>; typeof<StreamWriter> ] [ ".ctor" ] call
            && Array.tryHead call.Parameters = Some typeof<string>
    ]
    "uses the network",
    [
        memberAt typeof<Net.Http.HttpClient> [
            "GetAsync"
            "GetByteArrayAsync"
            "GetStreamAsync"
            "GetStringAsync"
            "Send"
            "SendAsync"
            "PostAsync"
            "PutAsync"
            "DeleteAsync"
            "PatchAsync"
        ]
        memberAt typeof<Net.Dns> [ "GetHostAddresses"; "GetHostAddressesAsync"; "GetHostEntry"; "GetHostEntryAsync" ]
        memberAt typeof<Net.Sockets.Socket> [
            "Connect"
            "ConnectAsync"
            "Send"
            "SendAsync"
            "Receive"
            "ReceiveAsync"
            "Bind"
            "Listen"
            "Accept"
            "AcceptAsync"
        ]
    ]
    "reads the clock",
    [
        memberOf [ typeof<DateTime>; typeof<DateTimeOffset> ] [ "get_Now"; "get_UtcNow"; "get_Today" ]
        memberAt typeof<Diagnostics.Stopwatch> [ "GetTimestamp"; "StartNew"; "Start"; "Stop"; "Restart" ]
        memberAt typeof<Environment> [ "get_TickCount"; "get_TickCount64" ]
        memberAt typeof<TimeProvider> [ "get_System" ]
    ]
    "uses chance",
    [
        memberAt typeof<Random> [ "get_Shared" ]
        memberAt typeof<Guid> [ "NewGuid" ]
        memberAt typeof<Security.Cryptography.RandomNumberGenerator> [
            "GetBytes"
            "GetNonZeroBytes"
            "Fill"
            "GetInt32"
            "GetItems"
            "GetString"
            "GetHexString"
        ]
        fun call -> memberAt typeof<Random> [ ".ctor" ] call && call.Parameters.Length = 0
    ]
    "uses a process-specific or identity hash",
    [
        memberOf [ typeof<string>; typeof<obj>; typeof<RuntimeHelpers> ] [ "GetHashCode" ]
        memberAt typeof<HashCode> [ "Combine"; "Add"; "ToHashCode" ]
    ]
    "uses the console", [ anyMember typeof<Console> ]
    "uses the process environment",
    [
        memberAt typeof<Environment> [
            "GetEnvironmentVariable"
            "GetEnvironmentVariables"
            "SetEnvironmentVariable"
            "GetCommandLineArgs"
            "GetFolderPath"
            "Exit"
            "FailFast"
            "get_CommandLine"
            "get_CurrentDirectory"
            "set_CurrentDirectory"
            "get_UserName"
            "get_UserDomainName"
            "get_MachineName"
            "get_ProcessId"
            "get_ProcessPath"
            "get_OSVersion"
            "get_ProcessorCount"
            "get_StackTrace"
            "get_NewLine"
        ]
        memberAt typeof<RuntimeInformation> [
            "get_OSDescription"
            "get_FrameworkDescription"
            "get_OSArchitecture"
            "get_ProcessArchitecture"
            "get_RuntimeIdentifier"
            "IsOSPlatform"
        ]
        memberAt typeof<Net.Dns> [ "GetHostName" ]
        memberAt typeof<Path> [ "GetTempPath"; "GetTempFileName" ]
        fun call -> memberAt typeof<Path> [ "GetFullPath" ] call && call.Parameters.Length = 1
    ]
    "uses the local time zone",
    [
        memberOf [ typeof<DateTime>; typeof<DateTimeOffset> ] [ "ToLocalTime" ]
        memberAt typeof<TimeZoneInfo> [ "get_Local"; "GetSystemTimeZones"; "FindSystemTimeZoneById" ]
    ]
    "uses the computer's language settings",
    [
        memberAt typeof<CultureInfo> [
            "get_CurrentCulture"
            "set_CurrentCulture"
            "get_CurrentUICulture"
            "set_CurrentUICulture"
            "get_InstalledUICulture"
        ]
        memberAt typeof<NumberFormatInfo> [ "get_CurrentInfo" ]
        memberAt typeof<StringComparer> [ "get_CurrentCulture"; "get_CurrentCultureIgnoreCase" ]
        currentNumberOrDate
        currentText
        currentLetter
    ]
    "uses processes",
    [
        memberAt typeof<Diagnostics.Process> [
            "Start"
            "GetCurrentProcess"
            "GetProcessById"
            "GetProcesses"
            "GetProcessesByName"
            "Kill"
            "CloseMainWindow"
            "WaitForExit"
            "WaitForExitAsync"
            "get_HasExited"
            "get_ExitCode"
            "get_WorkingSet64"
            "get_TotalProcessorTime"
            "get_MainModule"
            "get_MainWindowHandle"
            "Refresh"
        ]
    ]
    "uses garbage collector state",
    [
        memberAt typeof<GC> [
            "Collect"
            "GetTotalMemory"
            "GetGCMemoryInfo"
            "CollectionCount"
            "GetGeneration"
            "GetAllocatedBytesForCurrentThread"
            "GetTotalAllocatedBytes"
            "WaitForPendingFinalizers"
        ]
    ]
    "uses threads",
    [
        memberAt typeof<Environment> [ "get_CurrentManagedThreadId" ]
        memberAt typeof<Threading.Thread> [
            "Start"
            "Sleep"
            "Yield"
            "get_CurrentThread"
            "GetCurrentProcessorId"
            "Join"
        ]
        memberAt typeof<Threading.ThreadPool> [ "QueueUserWorkItem"; "UnsafeQueueUserWorkItem" ]
        memberAt typeof<Threading.Tasks.Task> [ "Run"; "Start"; "Delay" ]
    ]
]

let private callOf (method: MethodBase) arguments = {
    Method = method
    Arguments = arguments
    Parameters = method.GetParameters() |> Array.map _.ParameterType
}

/// Whether a format in the next instruction can decide what a call does.
let takesFormat (method: MethodBase) =
    method.Name = "ToString" && List.contains method.DeclaringType (dates @ unsigned @ signed)

let private hashes = [
    typeof<Security.Cryptography.SHA1>
    typeof<Security.Cryptography.SHA256>
    typeof<Security.Cryptography.SHA384>
    typeof<Security.Cryptography.SHA512>
    typeof<Security.Cryptography.MD5>
]

/// Members of .NET that only calculate, though their code goes through tables, caches or the processor's own
/// instructions, so that reading it cannot show it. One that depends on the language stands in the table of effects,
/// which is asked first.
let private calculations: (Type * string list) list = [
    yield
        typeof<string>,
        [
            ".ctor"
            "Substring"
            "Trim"
            "TrimStart"
            "TrimEnd"
            "PadLeft"
            "PadRight"
            "Insert"
            "Remove"
            "Split"
            "Join"
            "Concat"
            "ToUpperInvariant"
            "ToLowerInvariant"
            "ToCharArray"
            "Contains"
            "IndexOf"
            "LastIndexOf"
            "IndexOfAny"
            "StartsWith"
            "EndsWith"
            "Replace"
            "Equals"
            "op_Equality"
            "op_Inequality"
            "Compare"
            "CompareOrdinal"
            "IsNullOrEmpty"
            "IsNullOrWhiteSpace"
            "Normalize"
            "Clone"
            "ToString"
        ]
    yield
        typeof<char>,
        [
            "IsLetter"
            "IsDigit"
            "IsLetterOrDigit"
            "IsWhiteSpace"
            "IsUpper"
            "IsLower"
            "IsPunctuation"
            "IsControl"
            "IsNumber"
            "IsSeparator"
            "IsSymbol"
            "IsSurrogate"
            "GetNumericValue"
            "GetUnicodeCategory"
            "ToString"
            "ToUpperInvariant"
            "ToLowerInvariant"
            "ConvertFromUtf32"
            "ConvertToUtf32"
        ]
    yield
        typeof<DateTime>,
        [
            ".ctor"
            "Add"
            "AddYears"
            "AddMonths"
            "AddDays"
            "AddHours"
            "AddMinutes"
            "AddSeconds"
            "AddMilliseconds"
            "AddTicks"
            "Subtract"
            "op_Addition"
            "op_Subtraction"
            "Compare"
            "CompareTo"
            "Equals"
            "DaysInMonth"
            "IsLeapYear"
            "SpecifyKind"
        ]
    yield typeof<Convert>, [ "ToBase64String"; "FromBase64String"; "ToHexString"; "ToHexStringLower"; "FromHexString" ]
    yield
        typeof<Guid>,
        [ ".ctor"; "Parse"; "ToString"; "ToByteArray"; "Equals"; "CompareTo"; "op_Equality"; "op_Inequality" ]
    yield typeof<Enum>, [ "ToString"; "GetName"; "IsDefined"; "Parse" ]
    yield
        typeof<decimal>,
        [
            "op_Addition"
            "op_Subtraction"
            "op_Multiply"
            "op_Division"
            "op_Modulus"
            "op_UnaryNegation"
            "op_Implicit"
            "op_Explicit"
            "op_Equality"
            "op_Inequality"
            "op_LessThan"
            "op_GreaterThan"
            "op_LessThanOrEqual"
            "op_GreaterThanOrEqual"
            "Round"
            "Truncate"
            "Floor"
            "Ceiling"
            "Abs"
            "Compare"
            "CompareTo"
            "Equals"
        ]
    for hash in hashes do
        yield hash, [ "HashData" ]
]

let private readOnlySpan = core.GetType("System.ReadOnlySpan`1", true)

/// Everything that these offer is calculated from what they are given.
let private calculators = [ typeof<Math>; typeof<MathF>; typeof<Numerics.BitOperations> ]

/// Only data goes in: an object, a list or a culture could bring code of its own.
let private isData (kind: Type) =
    let simple (kind: Type) =
        kind.IsPrimitive
        || kind.IsEnum
        || kind = typeof<string>
        || kind = typeof<decimal>
        || kind = typeof<Guid>
        || List.contains kind dates
        || kind = typeof<TimeSpan>
        || kind.IsGenericParameter && kind.GetGenericParameterConstraints() |> Array.contains typeof<Enum>
    let isSpan =
        kind.IsGenericType && kind.GetGenericTypeDefinition() = readOnlySpan && simple (kind.GetGenericArguments()[0])
    simple kind || isSpan || kind.IsArray && simple (kind.GetElementType())

/// Texts can be compared by the rules of a language. The fixed ones are known by their numbers.
let private comparesFixed call =
    call.Parameters
    |> Array.indexed
    |> Array.forall (fun (index, kind) ->
        kind <> typeof<StringComparison>
        || match List.tryItem index call.Arguments with
           | Some(Constant mode) -> mode >= int StringComparison.InvariantCulture
           | _ -> false)

/// Whether this call is known to be pure without its code being read.
let isCalculation (method: MethodBase) arguments =
    let call = callOf method arguments
    let isListed =
        List.contains method.DeclaringType calculators
        || calculations
           |> List.exists (fun (owner, names) -> method.DeclaringType = owner && List.contains method.Name names)
    isFixedText call || isListed && Array.forall isData call.Parameters && comparesFixed call

/// A number that is read or written by the rules of the culture among its arguments, which is the last of them but for
/// a place for the answer.
let isNumberText (method: MethodBase) =
    List.contains method.DeclaringType numberTypes
    && List.contains method.Name [ "Parse"; "TryParse"; "ToString" ]
    && method.GetParameters()
       |> Array.forall (fun parameter ->
           let kind = parameter.ParameterType
           kind = typeof<IFormatProvider> || isData (if kind.IsByRef then kind.GetElementType() else kind))

let isThreadNumber (method: MethodBase) =
    method.DeclaringType = typeof<Environment> && method.Name = "get_CurrentManagedThreadId"

let find (method: MethodBase) arguments =
    let call = callOf method arguments
    table
    |> List.tryPick (fun (reason, members) ->
        if members |> List.exists (fun matches -> matches call) then Some reason else None)
