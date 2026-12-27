/// The settings of a program: the record that its `main` takes. They are read once, before
/// anything of the program runs.
namespace DotElm.Start

open System
open System.Globalization
open System.Text.Json
open Axial.Console
open DotElm

[<assembly: ElmPackage("dotelm/settings@1.0.0")>]
do ()

/// What the host found, not read yet.
type Given = {
    /// How messages name the file.
    File: string
    /// Its text, or nothing when there is no such file.
    Text: string option
    /// The environment variables that begin with `SETTING_`, without that beginning.
    Variables: (string * string) list
}

type ISettings =
    abstract Given: unit -> Given

[<RequireQualifiedAccess>]
type Kind =
    | Int
    | Float
    | Bool
    | String

type Wanted = { Name: string; Kind: Kind; IsOptional: bool }

/// The settings that were given, each of the kind that was asked for.
[<Sealed; ElmType("Settings.Start.Values")>]
type Values(found: Map<string, obj>) =
    inherit ElmValue()
    member _.Get<'A>(name: string) : 'A = unbox<'A> found[name]
    member _.Maybe<'A>(name: string) : DotElm.Core.Maybe<'A> =
        match Map.tryFind name found with
        | Some value -> DotElm.Core.Maybe<_>.Just(unbox<'A> value)
        | None -> DotElm.Core.Maybe<_>.Nothing.Value
    override this.Same(other, _) = obj.ReferenceEquals(this, other)
    override _.Show shown = shown.Text "<internals>"

/// Reads what was given. It only calculates. A message never repeats a value, which may be a password.
module Reading =
    /// `stopPort` is `STOP_PORT`.
    let variable (name: string) =
        String.collect
            (fun letter -> if Char.IsUpper letter then $"_{letter}" else string (Char.ToUpperInvariant letter))
            name

    /// `stopPort : Maybe Int`, as the compiler writes it.
    let wanted (text: string) =
        let parts = text.Split([| ':'; ' ' |], StringSplitOptions.RemoveEmptyEntries)
        let kind =
            match Array.last parts with
            | "Int" -> Kind.Int
            | "Float" -> Kind.Float
            | "Bool" -> Kind.Bool
            | _ -> Kind.String
        { Name = parts[0]; Kind = kind; IsOptional = parts.Length = 3 }

    let private described kind =
        match kind with
        | Kind.Int -> "a whole number"
        | Kind.Float -> "a number"
        | Kind.Bool -> "true or false"
        | Kind.String -> "a text"

    let private finite (number: float) = if Double.IsFinite number then Some(box number) else None

    let private ofJson kind (value: JsonElement) : obj option =
        match kind, value.ValueKind with
        | Kind.Int, JsonValueKind.Number ->
            match value.TryGetInt64() with
            | true, number -> Some(box number)
            | _ -> None
        | Kind.Float, JsonValueKind.Number -> finite (value.GetDouble())
        | Kind.Bool, (JsonValueKind.True | JsonValueKind.False) -> Some(box (value.GetBoolean()))
        | Kind.String, JsonValueKind.String -> Some(box (value.GetString()))
        | _ -> None

    let private ofVariable kind (text: string) : obj option =
        let culture = CultureInfo.InvariantCulture
        match kind with
        | Kind.Int ->
            match Int64.TryParse(text, NumberStyles.AllowLeadingSign, culture) with
            | true, number -> Some(box number)
            | _ -> None
        | Kind.Float ->
            match Double.TryParse(text, NumberStyles.Float, culture) with
            | true, number -> finite number
            | _ -> None
        | Kind.Bool ->
            match text with
            | "true" -> Some(box true)
            | "false" -> Some(box false)
            | _ -> None
        | Kind.String -> Some(box text)

    /// The fields of the file. `null` is the same as leaving it out.
    let private fields (given: Given) : Result<Map<string, JsonElement>, string> =
        match given.Text with
        | None -> Ok Map.empty
        | Some text ->
            try
                use document = JsonDocument.Parse text
                match document.RootElement.ValueKind with
                | JsonValueKind.Object ->
                    Ok(
                        Map.ofList [
                            for field in document.RootElement.EnumerateObject() do
                                if field.Value.ValueKind <> JsonValueKind.Null then field.Name, field.Value.Clone()
                        ]
                    )
                | _ -> Error $"{given.File} must be one JSON object, such as {{ \"port\": 502 }}."
            with :? JsonException as error ->
                let line = error.LineNumber.GetValueOrDefault() + 1L
                Error $"{given.File}:{line} is not JSON."

    /// Everything that is wrong at once, so that nobody has to start the program again for each.
    let values (wanted: Wanted list) (given: Given) : Result<Map<string, obj>, string list> =
        match fields given with
        | Error problem -> Error [ problem ]
        | Ok fields ->
            let variables = Map.ofList given.Variables
            let names = wanted |> List.map _.Name
            let unknown = [
                for KeyValue(name, _) in fields do
                    if not (List.contains name names) then
                        let known = String.Join(", ", names)
                        $"{given.File} has {name}, which is not a setting of this program. Its settings are {known}."
            ]
            let read setting =
                let variable = variable setting.Name
                let wrong (place: string) = Error $"{place} must be {described setting.Kind}."
                match Map.tryFind variable variables, Map.tryFind setting.Name fields with
                | Some text, _ when text <> "" ->
                    match ofVariable setting.Kind text with
                    | Some value -> Ok(Some(setting.Name, value))
                    | None -> wrong $"The environment variable SETTING_{variable}"
                | _, Some value ->
                    match ofJson setting.Kind value with
                    | Some value -> Ok(Some(setting.Name, value))
                    | None -> wrong $"{setting.Name} in {given.File}"
                | _ when setting.IsOptional -> Ok None
                | _ ->
                    Error(
                        $"{setting.Name} is missing. Give it in {given.File}, or as the environment variable "
                        + $"SETTING_{variable}: {described setting.Kind}."
                    )
            let results = wanted |> List.map read
            let problems =
                unknown
                @ (results
                   |> List.choose (function
                       | Error problem -> Some problem
                       | Ok _ -> None))
            if problems.IsEmpty then
                Ok(
                    results
                    |> List.choose (function
                        | Ok found -> found
                        | Error _ -> None)
                    |> Map.ofList
                )
            else
                Error problems

/// A program that begins by reading its settings.
[<Sealed; ElmType("Settings.Start.Program")>]
type Program(wanted: Wanted list, make: Values -> obj) =
    inherit ElmValue()
    override this.Same(other, _) = obj.ReferenceEquals(this, other)
    override _.Show shown = shown.Text "<internals>"

    interface IElmProgram with
        /// With wrong settings nothing of the program runs, and the exit code is 2.
        member _.Run(services, stop) =
            match Reading.values wanted (services.Get<ISettings>().Given()) with
            | Ok found -> (make (Values found) :?> IElmProgram).Run(services, stop)
            | Error problems ->
                List.iter Console.live.WriteErrorLine problems
                Threading.Tasks.Task.FromResult 2

[<AbstractClass; Sealed>]
type Start =
    [<Elm("Settings.Start.program"); Needs(typeof<ISettings>)>]
    static member Program(wanted: ElmList<string>, make: Fn<Values, 'P>) : Program =
        Program(wanted.ToArray() |> Array.map Reading.wanted |> List.ofArray, make.Call >> box)

    [<Elm("Settings.Start.int")>]
    static member Int(name: string, values: Values) : int64 = values.Get name
    [<Elm("Settings.Start.float")>]
    static member Float(name: string, values: Values) : float = values.Get name
    [<Elm("Settings.Start.bool")>]
    static member Bool(name: string, values: Values) : bool = values.Get name
    [<Elm("Settings.Start.string")>]
    static member String(name: string, values: Values) : string = values.Get name
    [<Elm("Settings.Start.maybeInt")>]
    static member MaybeInt(name: string, values: Values) : DotElm.Core.Maybe<int64> = values.Maybe name
    [<Elm("Settings.Start.maybeFloat")>]
    static member MaybeFloat(name: string, values: Values) : DotElm.Core.Maybe<float> = values.Maybe name
    [<Elm("Settings.Start.maybeBool")>]
    static member MaybeBool(name: string, values: Values) : DotElm.Core.Maybe<bool> = values.Maybe name
    [<Elm("Settings.Start.maybeString")>]
    static member MaybeString(name: string, values: Values) : DotElm.Core.Maybe<string> = values.Maybe name
