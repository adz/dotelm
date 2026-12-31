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
    && shared |> Option.exists (fun root ->
        match Path.GetRelativePath(root, path).Split(Path.DirectorySeparatorChar) with
        | [| family; version; _ |] -> family <> ".." && fst (Version.TryParse(version.Split('-')[0]))
        | _ -> false)

let isFramework (assembly: Assembly) =
    frameworks.GetValue(assembly, fun part ->
        let name = part.GetName()
        let isFSharp = name.Name = fsharp.Name && name.GetPublicKeyToken() = fsharp.GetPublicKeyToken()
        StrongBox(part = core || isFSharp || (not part.IsDynamic && isSharedPath part.Location))).Value

type Argument = Other | Caller | Null | Constant of int

type private Call = { Method: MethodBase; Arguments: Argument list; Parameters: Type array }

let private memberOf owners names call =
    List.contains call.Method.DeclaringType owners && List.contains call.Method.Name names

let private memberAt kind names = memberOf [ kind ] names
let private anyMember kind call = call.Method.DeclaringType = kind && not call.Method.IsConstructor
let private numberTypes = [
    typeof<sbyte>; typeof<byte>; typeof<int16>; typeof<uint16>; typeof<int>; typeof<uint32>
    typeof<int64>; typeof<uint64>; typeof<nativeint>; typeof<unativeint>; typeof<Int128>; typeof<UInt128>
    typeof<Half>; typeof<single>; typeof<double>; typeof<decimal>; typeof<Numerics.BigInteger>
]
let private dates = [ typeof<DateTime>; typeof<DateTimeOffset>; typeof<DateOnly>; typeof<TimeOnly> ]
let private missing call kind =
    match call.Parameters |> Array.tryFindIndex ((=) kind) with
    | None -> true
    | Some index -> List.tryItem index call.Arguments = Some Null

let private currentNumberOrDate call =
    memberOf (numberTypes @ dates) [ "Parse"; "TryParse"; "ParseExact"; "TryParseExact"; "ToString"; "TryFormat" ] call
    && missing call typeof<IFormatProvider>

let private currentText call =
    if not (memberAt typeof<string>
                [ "Compare"; "CompareTo"; "Equals"; "StartsWith"; "EndsWith"; "Contains"; "IndexOf"; "LastIndexOf"
                  "ToUpper"; "ToLower"; "Replace" ] call) then false
    else
        match call.Parameters |> Array.tryFindIndex ((=) typeof<StringComparison>) with
        | Some index ->
            match List.tryItem index call.Arguments with
            | Some (Constant 0 | Constant 1 | Caller) -> true
            | _ -> false
        | None when not (missing call typeof<CultureInfo>) -> false
        | None ->
            match call.Method.Name with
            | "Compare" | "CompareTo" | "ToUpper" | "ToLower" -> true
            | "StartsWith" | "EndsWith" | "IndexOf" | "LastIndexOf" -> call.Parameters[0] = typeof<string>
            | "Replace" -> Array.contains typeof<CultureInfo> call.Parameters
            | _ -> false

let private table : (string * (Call -> bool) list) list = [
    "calls native code", [ fun call ->
        call.Method.Attributes.HasFlag MethodAttributes.PinvokeImpl && not (isFramework call.Method.Module.Assembly) ]
    "uses a thread lock", [ fun call ->
        call.Method.GetMethodImplementationFlags().HasFlag MethodImplAttributes.Synchronized ]
    "uses files", [
        anyMember typeof<File>; anyMember typeof<Directory>
        memberOf [ typeof<FileInfo>; typeof<DirectoryInfo>; typeof<FileStream> ] [ ".ctor" ]
        memberAt typeof<FileSystemInfo>
            [ "get_Exists"; "get_Attributes"; "set_Attributes"; "get_CreationTime"; "get_CreationTimeUtc"
              "get_LastAccessTime"; "get_LastAccessTimeUtc"; "get_LastWriteTime"; "get_LastWriteTimeUtc"
              "Delete"; "Refresh"; "ResolveLinkTarget" ]
        memberAt typeof<FileInfo> [ "get_Length"; "Open"; "OpenRead"; "OpenWrite"; "MoveTo"; "CopyTo" ]
        memberAt typeof<DirectoryInfo>
            [ "Create"; "CreateSubdirectory"; "MoveTo"; "GetFiles"; "GetDirectories"; "GetFileSystemInfos"
              "EnumerateFiles"; "EnumerateDirectories"; "EnumerateFileSystemInfos" ]
        fun call -> memberOf [ typeof<StreamReader>; typeof<StreamWriter> ] [ ".ctor" ] call
                    && Array.tryHead call.Parameters = Some typeof<string> ]
    "uses the network", [
        memberAt typeof<Net.Http.HttpClient>
            [ "GetAsync"; "GetByteArrayAsync"; "GetStreamAsync"; "GetStringAsync"; "Send"; "SendAsync"; "PostAsync"
              "PutAsync"; "DeleteAsync"; "PatchAsync" ]
        memberAt typeof<Net.Sockets.Socket>
            [ "Connect"; "ConnectAsync"; "Send"; "SendAsync"; "Receive"; "ReceiveAsync"
              "Bind"; "Listen"; "Accept"; "AcceptAsync" ] ]
    "reads the clock", [
        memberOf [ typeof<DateTime>; typeof<DateTimeOffset> ] [ "get_Now"; "get_UtcNow"; "get_Today" ]
        memberAt typeof<Diagnostics.Stopwatch> [ "GetTimestamp"; "StartNew"; "Start"; "Stop"; "Restart" ]
        memberAt typeof<Environment> [ "get_TickCount"; "get_TickCount64" ]
        memberAt typeof<TimeProvider> [ "get_System" ] ]
    "uses chance", [
        memberAt typeof<Random> [ "get_Shared" ]; memberAt typeof<Guid> [ "NewGuid" ]
        memberAt typeof<Security.Cryptography.RandomNumberGenerator>
            [ "GetBytes"; "GetNonZeroBytes"; "Fill"; "GetInt32"; "GetItems"; "GetString"; "GetHexString" ]
        fun call -> memberAt typeof<Random> [ ".ctor" ] call && call.Parameters.Length = 0 ]
    "uses a process-specific or identity hash", [
        memberOf [ typeof<string>; typeof<obj>; typeof<RuntimeHelpers> ] [ "GetHashCode" ]
        memberAt typeof<HashCode> [ "Combine"; "Add"; "ToHashCode" ] ]
    "uses the console", [ anyMember typeof<Console> ]
    "uses the process environment", [
        memberAt typeof<Environment>
            [ "GetEnvironmentVariable"; "GetEnvironmentVariables"; "SetEnvironmentVariable"; "GetCommandLineArgs"
              "GetFolderPath"; "Exit"; "FailFast"; "get_CommandLine"; "get_CurrentDirectory"; "set_CurrentDirectory"
              "get_UserName"; "get_UserDomainName"; "get_MachineName"; "get_ProcessId"; "get_ProcessPath"
              "get_OSVersion"; "get_ProcessorCount"; "get_StackTrace"; "get_NewLine" ]
        memberAt typeof<RuntimeInformation>
            [ "get_OSDescription"; "get_FrameworkDescription"; "get_OSArchitecture"; "get_ProcessArchitecture"
              "get_RuntimeIdentifier"; "IsOSPlatform" ]
        memberAt typeof<Path> [ "GetTempPath"; "GetTempFileName" ]
        fun call -> memberAt typeof<Path> [ "GetFullPath" ] call && call.Parameters.Length = 1 ]
    "uses the local time zone", [
        memberOf [ typeof<DateTime>; typeof<DateTimeOffset> ] [ "ToLocalTime" ]
        memberAt typeof<TimeZoneInfo> [ "get_Local"; "GetSystemTimeZones"; "FindSystemTimeZoneById" ] ]
    "uses the computer's language settings", [
        memberAt typeof<CultureInfo> [ "get_CurrentCulture"; "set_CurrentCulture"; "get_CurrentUICulture"
                                       "set_CurrentUICulture"; "get_InstalledUICulture" ]
        memberAt typeof<NumberFormatInfo> [ "get_CurrentInfo" ]
        memberAt typeof<StringComparer> [ "get_CurrentCulture"; "get_CurrentCultureIgnoreCase" ]
        currentNumberOrDate; currentText ]
    "uses processes", [
        memberAt typeof<Diagnostics.Process>
            [ "Start"; "GetCurrentProcess"; "GetProcessById"; "GetProcesses"; "GetProcessesByName"; "Kill"
              "CloseMainWindow"; "WaitForExit"; "WaitForExitAsync"; "get_HasExited"; "get_ExitCode"; "get_WorkingSet64"
              "get_TotalProcessorTime"; "get_MainModule"; "get_MainWindowHandle"; "Refresh" ] ]
    "uses garbage collector state", [
        memberAt typeof<GC>
            [ "Collect"; "GetTotalMemory"; "GetGCMemoryInfo"; "CollectionCount"; "GetGeneration"
              "GetAllocatedBytesForCurrentThread"; "GetTotalAllocatedBytes"; "WaitForPendingFinalizers" ] ]
    "uses threads", [
        memberAt typeof<Threading.Thread> [ "Start"; "Sleep"; "Yield"; "get_CurrentThread"; "Join" ]
        memberAt typeof<Threading.ThreadPool> [ "QueueUserWorkItem"; "UnsafeQueueUserWorkItem" ]
        memberAt typeof<Threading.Tasks.Task> [ "Run"; "Start"; "Delay" ] ]
]

let find (method: MethodBase) arguments =
    let parameters = method.GetParameters() |> Array.map _.ParameterType
    let call = { Method = method; Arguments = arguments; Parameters = parameters }
    table |> List.tryPick (fun (reason, members) ->
        if members |> List.exists (fun matches -> matches call) then Some reason else None)
