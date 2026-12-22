namespace Example.Web

open System.Threading.Tasks
open Microsoft.Data.Sqlite
open DotElm
open DotElm.Core

/// Elm's `Connection.Connection`.
[<ElmType("Connection.Connection"); Sealed>]
type Connection(connection: SqliteConnection) =
    inherit ElmValue()
    member _.Sqlite = connection
    /// SQLite's own answer: outside a transaction each statement commits by itself.
    member _.InTransaction = SQLitePCL.raw.sqlite3_get_autocommit connection.Handle = 0
    override this.Same(other, _) = obj.ReferenceEquals(this, other)
    override _.Show shown = shown.Text "<internals>"

[<AbstractClass; Sealed>]
type Connections =
    [<Elm("Connection.connect"); Needs(typeof<IDatabase>)>]
    static member Connect() : DotElm.Core.Task<string, Connection> =
        Work.Open<string, Connection>(
            (fun services stop -> task {
                try
                    let! connection = services.Get<IDatabase>().Open stop
                    return Result<string, Connection>.Ok(Connection connection) :> Result<string, Connection>
                with :? SqliteException as error ->
                    return Result<string, Connection>.Err error.Message
            }),
            fun connection -> task {
                // Closing gives the connection back to a pool, which must not get an open transaction.
                if connection.InTransaction then
                    use undo = connection.Sqlite.CreateCommand(CommandText = "rollback")
                    undo.ExecuteNonQuery() |> ignore
                connection.Sqlite.Dispose()
            }
        )
    [<Elm("Connection.perform"); Effect("database")>]
    static member Perform<'X>
        (connection: Connection, statement: string, values: ElmList<Value>)
        : DotElm.Core.Task<'X, ElmTuple<Maybe<string>, bool>> =
        Work.Start<'X, ElmTuple<Maybe<string>, bool>>(fun _ stop -> task {
            let! (problem: Maybe<string>) = task {
                try
                    use command = connection.Sqlite.CreateCommand(CommandText = statement)
                    values.ToArray()
                    |> Array.iteri (fun index value ->
                        command.Parameters.AddWithValue($"?{index + 1}", value.Object) |> ignore)
                    let! _ = command.ExecuteNonQueryAsync stop
                    return Maybe<string>.Nothing.Value :> Maybe<string>
                with
                // The second: a place in the statement has no value.
                | :? SqliteException as error -> return Maybe<string>.Just error.Message :> Maybe<string>
                | :? System.InvalidOperationException as error ->
                    return Maybe<string>.Just error.Message :> Maybe<string>
            }
            return Result<_, _>.Ok(ElmTuple<_, _>(problem, connection.InTransaction)) :> Result<_, _>
        })
    [<Elm("Connection.closing")>]
    static member Closing<'X, 'A>(work: DotElm.Core.Task<'X, 'A>) = Work.Scoped work
