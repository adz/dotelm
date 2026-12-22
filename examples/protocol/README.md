# A protocol as state machines

The Elm that a [grammar for messages](../../dev-docs/message-grammar.md) should give for one Modbus request, and two state
machines that use it. The grammar has no compiler yet: the modules in `src/Modbus/` are written by hand.

| Module | What it is |
| --- | --- |
| `Modbus.ReadHoldingRegisters` | The request and its answer, read and written |
| `Modbus.Serial` | The frame around them on a serial line |
| `Poll` | Asks a device every second, and again when no good answer comes |
| `Gateway` | Answers as a device, whose value comes from a sensor that needs time |

`checks/GatewayChecks.elm` says that nobody who asked is forgotten or answered twice, and that is proved.

```sh
dotelm check --project examples/protocol
```
