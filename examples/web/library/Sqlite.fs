namespace Example.Web

open System
open System.Threading
open System.Threading.Tasks
open Microsoft.Data.Sqlite
open Axial
open DotElm
open DotElm.Core

/// Which database the program's queries are about.
type IDatabase =
    abstract Open: stop: CancellationToken -> Task<SqliteConnection>

type SqliteDatabase(path: string) =
    let text = SqliteConnectionStringBuilder(DataSource = path).ToString()
    interface IDatabase with
        member _.Open stop = task {
            let connection = new SqliteConnection(text)
            try
                do! connection.OpenAsync stop
                return connection
            with _ ->
                connection.Dispose()
                return raise (exn "the database cannot be opened")
        }

/// Elm's `Sqlite.Value`: what SQLite stores, as .NET has it.
[<ElmType("Sqlite.Value"); Sealed>]
type Value(value: obj) =
    inherit ElmValue()
    member _.Object = value
    override _.Same(other, _) = value.Equals((other :?> Value).Object)
    override _.Show shown =
        shown.Text(
            match value with
            | :? DBNull -> "null"
            | value -> Convert.ToString(value, Globalization.CultureInfo.InvariantCulture)
        )

[<AbstractClass; Sealed>]
type Sqlite =
    [<Elm("Sqlite.int")>]
    static member Int(value: int64) = Value value
    [<Elm("Sqlite.text")>]
    static member Text(value: string) = Value value
    [<Elm("Sqlite.null")>]
    static member Null() = Value DBNull.Value
    [<Elm("Sqlite.asInt")>]
    static member AsInt(value: Value) : Maybe<int64> =
        match value.Object with
        | :? int64 as number -> Maybe<int64>.Just number
        | _ -> Maybe<int64>.Nothing.Value
    [<Elm("Sqlite.asText")>]
    static member AsText(value: Value) : Maybe<string> =
        match value.Object with
        | :? string as text -> Maybe<string>.Just text
        | _ -> Maybe<string>.Nothing.Value

    /// SQLite's own refusals are answers. Anything else is a fault.
    static member internal Try(work: CancellationToken -> Task<'A>) : Flow<World, string, 'A> =
        Flow.attemptTask work
        |> Flow.recover (function
            | :? SqliteException as error -> Flow.fail error.Message
            // A place in the statement has no value.
            | :? InvalidOperationException as error -> Flow.fail error.Message
            | error -> Flow.die error)

    /// Values never become part of the statement: SQLite gets them beside it.
    static member internal Command(connection: SqliteConnection, statement: string, values: ElmList<Value>) =
        let command = connection.CreateCommand(CommandText = statement)
        values.ToArray()
        |> Array.iteri (fun index value -> command.Parameters.AddWithValue($"?{index + 1}", value.Object) |> ignore)
        command

    static member private Do
        (
            problem: Fn<string, 'X>,
            statement: string,
            values: ElmList<Value>,
            work: SqliteCommand -> CancellationToken -> Task<'A>
        ) : DotElm.Core.Task<'X, 'A> =
        let steps = flow {
            let! database = Flow.envWith (fun (world: World) -> world.Get<IDatabase>())
            return!
                Sqlite.Try(fun stop -> task {
                    use! connection = database.Open stop
                    use command = Sqlite.Command(connection, statement, values)
                    return! work command stop
                })
        }
        Task<_, _>(steps |> Flow.mapError problem.Call)
    [<Elm("Sqlite.query"); Needs(typeof<IDatabase>)>]
    static member Query<'X>
        (problem: Fn<string, 'X>, statement: string, values: ElmList<Value>)
        : DotElm.Core.Task<'X, ElmList<ElmList<Value>>> =
        Sqlite.Do(
            problem,
            statement,
            values,
            fun command stop -> task {
                use! reader = command.ExecuteReaderAsync stop
                let rows = ResizeArray<ElmList<Value>>()
                let mutable more = true
                while more do
                    let! found = reader.ReadAsync stop
                    more <- found
                    if found then
                        rows.Add(
                            ElmList<Value>.Of [|
                                for column in 0 .. reader.FieldCount - 1 -> Value(reader.GetValue column)
                            |]
                        )
                return ElmList<_>.Of(rows.ToArray())
            }
        )
    [<Elm("Sqlite.change"); Needs(typeof<IDatabase>)>]
    static member Change<'X>
        (problem: Fn<string, 'X>, statement: string, values: ElmList<Value>)
        : DotElm.Core.Task<'X, int64> =
        Sqlite.Do(
            problem,
            statement,
            values,
            fun command stop -> task {
                let! count = command.ExecuteNonQueryAsync stop
                return int64 count
            }
        )
