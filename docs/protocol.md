# Talking to a running compiler

Keep a compiler running to check edits without starting from scratch. In one terminal, from this repository:

```bash
dotelm serve --project examples/contracts --pipe docs-guides
```

It prints `ready`. In another terminal:

```bash
dotelm check --project examples/contracts --pipe docs-guides
```

This project passes with exit code 0 and no output. Without a running compiler, `--fresh` in place of `--pipe NAME` gives
the same answer from nothing. Stop the server with Ctrl+C when finished.

## Check files on disk

Use the same pipe name for the server and its clients. Each check asks the compiler to read the project, find changes,
and return the complete diagnostics, not just new ones. A diagnostic includes the offending source line.

The client makes the project path absolute in its own working folder. You do not need to track source versions when
using the CLI: the server owns the difference between its sources and the files on disk. Library changes can also be
reloaded through the wire protocol.

## Build a development image

The build subcommand also accepts `--pipe` with a project selection, assembly name and optional main value. It checks,
builds, loads and starts a development image before replying. A failed check or an image that cannot start leaves the
last good image in place. The first build compiles every module reached by the roots; later builds reuse unchanged ones.

## Connect another tool

The named pipe carries one UTF-8 JSON request per line and one JSON reply per line. A status request is:

```json
{"protocol":1,"op":"status"}
```

A new server replies:

```json
{"protocol":1,"version":0,"sources":[]}
```

Tools that send whole-file edits must use the next version number. A stale request is refused without changing state;
ask for status again and resend the difference. Request errors use the `S` codes in [codes.md](codes.md).

The edit conversation, diagnostic fields, disk-backed requests and development-image protocol are specified in
[dev-docs/protocol.md](../dev-docs/protocol.md).
