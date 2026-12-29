/// The proved protocol against the real SQLite: whatever the statements, all of them happen or none.
module Example.Web.Tests.TransactionTests

open System
open System.IO
open System.Threading
open Example.Web
open Microsoft.Data.Sqlite
open DotElm
open DotElm.Core
open DotElm.Tests
open DotElm.Tests.Libraries
open Xunit

let private library = Path.Combine(root, "examples", "web", "library")

/// Runs the statements that the table `script` lists.
let private program =
    """module Main exposing (main)

import Sqlite
import Task exposing (Task)
import Transaction


main : Task String ()
main =
    Sqlite.query identity "select sql from script order by id" []
        |> Task.andThen (List.filterMap statement >> Transaction.run identity)


statement : List Sqlite.Value -> Maybe Transaction.Statement
statement row =
    List.head row |> Maybe.andThen Sqlite.asText |> Maybe.map (\sql -> { sql = sql, values = [] })
"""

let private image =
    lazy (loadedWith (withLibraries [ library ] [ typeof<WebApp>.Assembly ]) [ source "Main" program ] "Main.main")

type private Database() =
    let path = Path.Combine(Path.GetTempPath(), $"elm-transaction-{Guid.NewGuid():N}.db")
    let connection = new SqliteConnection($"Data Source={path};Pooling=False")
    do connection.Open()
    member _.Path = path
    member _.Run(text: string) =
        use command = connection.CreateCommand(CommandText = text)
        command.CommandTimeout <- 2
        command.ExecuteNonQuery() |> ignore
    member _.Items =
        use command = connection.CreateCommand(CommandText = "select id, name from item order by id")
        use reader = command.ExecuteReader()
        [
            while reader.Read() do
                reader.GetInt64 0, reader.GetString 1
        ]
    member this.Script(statements: string list) =
        this.Run "create table if not exists script (id integer primary key, sql text); delete from script"
        use fill = connection.CreateCommand(CommandText = "insert into script (sql) values ($sql)")
        let sql = fill.Parameters.Add("$sql", SqliteType.Text)
        for statement in statements do
            sql.Value <- statement
            fill.ExecuteNonQuery() |> ignore
    /// The exit code of the program for the script, with the connections of a pool as an app has them.
    member _.RunScript(stop: CancellationToken) =
        let services = Services.None.With<IClock>(SimulatedClock()).With<IDatabase>(SqliteDatabase path)
        Host.Run(image.Value, services, stop).GetAwaiter().GetResult()
    member this.Transact(statements: string list) =
        this.Script statements
        this.RunScript CancellationToken.None
    interface IDisposable with
        member _.Dispose() =
            connection.Dispose()
            SqliteConnection.ClearAllPools()
            File.Delete path

let private table = "create table item (id integer primary key, name text not null); insert into item values (1, 'one')"

let private pool = [
    fun (at: int) -> $"insert into item values ({at}, 'new {at}')"
    fun at -> $"update item set name = 'changed {at}' where id = {at}"
    fun at -> $"delete from item where id = {at}"
    // These fail when the item is there, and the second makes SQLite undo the whole transaction by itself.
    fun at -> $"insert or fail into item values ({at}, 'again')"
    fun at -> $"insert or rollback into item values ({at}, 'again')"
]

[<Fact>]
let ``any statements all happen or none does`` () =
    use database = new Database()
    use expected = new Database()
    database.Run table
    let random = Random 20261222
    let mutable happened, undone = 0, 0
    for round in 1..150 do
        let statements = [
            for _ in 1 .. random.Next 6 do
                if random.Next 25 = 0 then
                    "insert into nowhere values (1)"
                else
                    pool[random.Next pool.Length](random.Next(1, 9))
        ]
        let before = database.Items
        expected.Run "drop table if exists item"
        expected.Run "create table item (id integer primary key, name text not null)"
        for id, name in before do
            expected.Run $"insert into item values ({id}, '{name}')"
        let works =
            statements
            |> List.forall (fun statement ->
                try
                    expected.Run statement
                    true
                with :? SqliteException ->
                    false)
        let code = database.Transact statements
        Assert.Equal((round, (if works then expected.Items else before)), (round, database.Items))
        Assert.Equal((round, works), (round, (code = 0)))
        if works then happened <- happened + 1 else undone <- undone + 1
    Assert.InRange(happened, 20, 130)
    Assert.InRange(undone, 20, 130)

[<Fact>]
let ``a statement that ends the transaction is an error, and nothing after it runs`` () =
    use database = new Database()
    database.Run table
    let code =
        database.Transact [ "insert into item values (2, 'two')"; "commit"; "insert into item values (3, 'three')" ]
    Assert.NotEqual(0, code)
    Assert.Equal<(int64 * string) list>([ 1L, "one"; 2L, "two" ], database.Items)

[<Fact>]
let ``a program stopped halfway leaves nothing behind and no transaction open`` () =
    use database = new Database()
    database.Run table
    use stop = new CancellationTokenSource()
    // Together they take most of a second or more, so the stop comes in the middle.
    database.Script [
        for step in 1..200 ->
            $"insert into item with recursive n(x) as (select {step * 100000} union all select x + 1 from n "
            + $"where x < {step * 100000 + 20000}) select x, 'item' from n"
    ]
    let run =
        System.Threading.Tasks.Task.Run(fun () ->
            try
                database.RunScript stop.Token
            with :? OperationCanceledException ->
                -1)
    // The transaction has begun once another connection may not write. A command would wait a second for its turn, and
    // the program can be done by then, so SQLite is asked without one.
    let busy () =
        use other = new SqliteConnection($"Data Source={database.Path};Pooling=False")
        other.Open()
        match SQLitePCL.raw.sqlite3_exec (other.Handle, "begin immediate") with
        | SQLitePCL.raw.SQLITE_BUSY -> true
        | SQLitePCL.raw.SQLITE_OK -> false
        | other -> failwith $"SQLite answers {other}."
    Assert.True(SpinWait.SpinUntil(Func<bool>(busy), TimeSpan.FromSeconds 20.), "it never began")
    stop.Cancel()
    Assert.NotEqual(0, run.WaitAsync(TimeSpan.FromSeconds 20.).GetAwaiter().GetResult())
    Assert.Equal<(int64 * string) list>([ 1L, "one" ], database.Items)
    // The same connection may come back from the pool.
    Assert.Equal(0, database.Transact [ "insert into item values (2, 'two')" ])
    Assert.Equal<(int64 * string) list>([ 1L, "one"; 2L, "two" ], database.Items)

[<Fact>]
let ``the protocol's rules are proved`` () =
    quickCompiler.Force() |> ignore
    let surroundings = DotElm.Tests.TestSurroundings.current ()
    let report =
        DotElm.Cli.Proving.prove (DotElm.Cli.Proving.Known []) surroundings library { own with IsLibrary = true } []
        |> DotElm.Cli.Host.run
        |> Result.defaultWith failwith
        |> Result.defaultWith (DotElm.Cli.Diagnostics.text >> failwith)
    let answers = List.ofSeq report.Answers
    Assert.Equal(5, answers.Length)
    for answer in answers do
        Assert.True((answer.Verdict = DotElm.Cli.Checks.Verdict.Proved), answer.Diagnostic.Found)
