/// The proved protocol against the real SQLite: whatever the statements, all of them happen or none.
module Example.Web.Tests.TransactionTests

open System
open System.IO
open System.Threading
open Example.Web
open Microsoft.Data.Sqlite
open DotElm
open DotElm.Core
open DotElm.Compiler
open DotElm.Compiler.Checking
open Xunit

let private root =
    let rec up folder =
        if File.Exists(Path.Combine(folder, "DotElm.slnx")) then folder else up (Path.GetDirectoryName folder)
    up AppContext.BaseDirectory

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
    lazy
        (let catalog =
            DotElm.Cli.Catalogs.loadWith root [ Path.Combine(root, "examples", "web", "library") ]
            |> DotElm.Cli.Host.run
            |> Result.defaultWith (Diagnostics.text >> failwith)
         let bytes =
             Build.program
                 "Script"
                 catalog
                 [ typeof<Order>.Assembly; typeof<WebApp>.Assembly ]
                 [ { Id = { Package = "app"; Name = [ "Main" ] }; Path = "src/Main.elm"; Text = program } ]
                 (Build.Purpose.Run "Main.main")
             |> Result.defaultWith failwith
         Host.Load(new MemoryStream(bytes)))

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
    /// The exit code of the program, with the connections of a pool as an app has them.
    member this.Transact(statements: string list, ?stop: CancellationToken) =
        this.Run "create table if not exists script (id integer primary key, sql text); delete from script"
        use fill = connection.CreateCommand(CommandText = "insert into script (sql) values ($sql)")
        let sql = fill.Parameters.Add("$sql", SqliteType.Text)
        for statement in statements do
            sql.Value <- statement
            fill.ExecuteNonQuery() |> ignore
        let services = Services.None.With<IClock>(SimulatedClock()).With<IDatabase>(SqliteDatabase path)
        Host.Run(image.Value, services, defaultArg stop CancellationToken.None).GetAwaiter().GetResult()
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
    // Each takes some hundredths of a second, so the stop comes in the middle.
    let many = [
        for step in 1..200 ->
            $"insert into item with recursive n(x) as (select {step * 100000} union all select x + 1 from n "
            + $"where x < {step * 100000 + 20000}) select x, 'item' from n"
    ]
    let run =
        System.Threading.Tasks.Task.Run(fun () ->
            try
                database.Transact(many, stop.Token)
            with :? OperationCanceledException ->
                -1)
    // The transaction has begun once another connection may not write.
    let busy () =
        use other = new SqliteConnection($"Data Source={database.Path};Pooling=False;Default Timeout=1")
        other.Open()
        use command = other.CreateCommand(CommandText = "begin immediate; rollback")
        try
            command.ExecuteNonQuery() |> ignore
            false
        with :? SqliteException ->
            true
    Assert.True(SpinWait.SpinUntil(Func<bool>(busy), TimeSpan.FromSeconds 20.), "it never began")
    stop.Cancel()
    Assert.NotEqual(0, run.WaitAsync(TimeSpan.FromSeconds 20.).GetAwaiter().GetResult())
    Assert.Equal<(int64 * string) list>([ 1L, "one" ], database.Items)
    // The same connection may come back from the pool.
    Assert.Equal(0, database.Transact [ "insert into item values (2, 'two')" ])
    Assert.Equal<(int64 * string) list>([ 1L, "one"; 2L, "two" ], database.Items)

[<Fact>]
let ``the protocol's rules are proved`` () =
    let library = Path.Combine(root, "examples", "web", "library")
    let sources = [
        for part in [ "src"; "checks" ] do
            let folder = Path.Combine(library, part)
            for path in Directory.GetFiles(folder, "*.elm", SearchOption.AllDirectories) |> Array.sort do
                let name = Path.ChangeExtension(Path.GetRelativePath(folder, path), null)
                {
                    Id = { Package = "app"; Name = List.ofArray (name.Split Path.DirectorySeparatorChar) }
                    Path = $"{part}/{name}.elm"
                    Text = File.ReadAllText path
                }
    ]
    let report =
        DotElm.Cli.Catalogs.load root
        |> Axial.Flow.bind (DotElm.Cli.Catalogs.forProject library)
        |> DotElm.Cli.Host.run
        |> Result.bind (fun catalog ->
            Build.properties
                catalog
                [ typeof<Order>.Assembly ]
                (fst (DotElm.Cli.Host.readSurroundings ()))
                false
                sources)
        |> Result.defaultWith (Diagnostics.text >> failwith)
    let answers = List.ofSeq report.Answers
    Assert.Equal(5, answers.Length)
    for answer in answers do
        Assert.True((answer.Verdict = Checks.Verdict.Proved), answer.Diagnostic.Found)
