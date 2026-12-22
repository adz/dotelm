namespace Example.Web

open Axial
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
        let opened = flow {
            let! database = Flow.envWith (fun (world: World) -> world.Get<IDatabase>())
            let! connection = Sqlite.Try database.Open
            return Connection connection
        }
        // Closing gives the connection back to a pool, which must not get an open transaction.
        let close (connection: Connection) =
            Flow.sync (fun () ->
                if connection.InTransaction then
                    use undo = connection.Sqlite.CreateCommand(CommandText = "rollback")
                    undo.ExecuteNonQuery() |> ignore
                connection.Sqlite.Dispose())
        Task<_, _>(Flow.scopeAcquireRelease opened close)

    [<Elm("Connection.perform"); Effect("database")>]
    static member Perform
        (connection: Connection, statement: string, values: ElmList<Value>)
        : DotElm.Core.Task<'X, ElmTuple<Maybe<string>, bool>> =
        let run =
            Sqlite.Try(fun stop -> task {
                use command = Sqlite.Command(connection.Sqlite, statement, values)
                let! _ = command.ExecuteNonQueryAsync stop
                return Maybe<string>.Nothing.Value :> Maybe<string>
            })
        Task<_, _>(
            flow {
                let! problem = run |> Flow.recover (fun problem -> Flow.succeed (Maybe<string>.Just problem))
                return ElmTuple<_, _>(problem, connection.InTransaction)
            }
        )

    [<Elm("Connection.closing")>]
    static member Closing(work: DotElm.Core.Task<'X, 'A>) : DotElm.Core.Task<'X, 'A> = Task<_, _>(Flow.scoped work.Flow)
