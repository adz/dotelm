namespace Example.Web

open System
open System.Threading
open System.Threading.Tasks
open Microsoft.Data.Sqlite
open Termacy.Elm
open Termacy.Elm.Core

/// Which database the program's queries are about.
type IDatabase =
    abstract Open: stop: CancellationToken -> Task<SqliteConnection>

type SqliteDatabase(path: string) =
    let text = SqliteConnectionStringBuilder(DataSource = path).ToString()

    interface IDatabase with
        member _.Open stop =
            task {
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

    /// Values never become part of the statement: SQLite gets them beside it.
    static member private Do<'X, 'A>
        (
            problem: Fn<string, 'X>,
            statement: string,
            values: ElmList<Value>,
            work: SqliteCommand -> CancellationToken -> Task<'A>
        ) =
        Work.Start<'X, 'A>(fun services stop ->
            task {
                try
                    use! connection = services.Get<IDatabase>().Open stop
                    use command = connection.CreateCommand(CommandText = statement)

                    values.ToArray()
                    |> Array.iteri (fun index value ->
                        command.Parameters.AddWithValue($"?{index + 1}", value.Object) |> ignore)

                    let! answer = work command stop
                    return Result<'X, 'A>.Ok answer :> Result<'X, 'A>
                with
                | :? SqliteException as error -> return Result<'X, 'A>.Err(problem.Call error.Message)
                // A place in the statement has no value.
                | :? InvalidOperationException as error -> return Result<'X, 'A>.Err(problem.Call error.Message)
            })

    [<Elm("Sqlite.query"); Needs(typeof<IDatabase>)>]
    static member Query<'X>
        (problem: Fn<string, 'X>, statement: string, values: ElmList<Value>)
        : Termacy.Elm.Core.Task<'X, ElmList<ElmList<Value>>> =
        Sqlite.Do(
            problem,
            statement,
            values,
            fun command stop ->
                task {
                    use! reader = command.ExecuteReaderAsync stop
                    let rows = ResizeArray<ElmList<Value>>()
                    let mutable more = true

                    while more do
                        let! found = reader.ReadAsync stop
                        more <- found

                        if found then
                            rows.Add(
                                ElmList<Value>.Of
                                    [| for column in 0 .. reader.FieldCount - 1 -> Value(reader.GetValue column) |]
                            )

                    return ElmList<_>.Of(rows.ToArray())
                }
        )

    [<Elm("Sqlite.change"); Needs(typeof<IDatabase>)>]
    static member Change<'X>
        (problem: Fn<string, 'X>, statement: string, values: ElmList<Value>)
        : Termacy.Elm.Core.Task<'X, int64> =
        Sqlite.Do(
            problem,
            statement,
            values,
            fun command stop ->
                task {
                    let! count = command.ExecuteNonQueryAsync stop
                    return int64 count
                }
        )
