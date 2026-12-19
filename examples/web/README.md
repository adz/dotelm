# A small web app

Customers in a SQLite file, shown and renamed in a browser. It listens on this machine only and has no sign-in.

- `app` is the application, all of it ordinary Elm: its paths, pages and queries.
- `library` is what it is built with: `Path`, `Html` and `Web` in Elm, and `Server` and `Sqlite` with their .NET side in F#.
- `host` runs a compiled app with a real server and a database file.
- `tests` runs it against a list of requests and against a real address, and checks that wrong links do not compile.

From the top of the repository, after `mise run check`:

```sh
dotnet src/Termacy.Elm.Cli/bin/Debug/net10.0/termacy-elm.dll build --project examples/web/app --main Main.main --out /tmp/customers.dll \
  --library examples/web/library --assembly examples/web/library/bin/Debug/net10.0/Example.Web.dll
sqlite3 /tmp/customers.db "create table customer (id integer primary key, name text not null); insert into customer values (1, 'Ada')"
dotnet examples/web/host/bin/Debug/net10.0/Example.Web.Host.dll /tmp/customers.dll /tmp/customers.db 5080
```
