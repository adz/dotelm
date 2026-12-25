# Modbus TCP

`Modbus` reads and writes PLCs, I/O modules, drives and meters over the network. It comes with dotelm, so a control
program for such equipment needs no .NET code.

## Try it

`examples/modbus` in dotelm's repository controls a tank. Start the pretend tank in one terminal, from there:

```bash
dotnet run --project examples/modbus/device
```

and the program in another:

```bash
dotelm run --project examples/modbus
```

The pretend tank prints its level, temperature and outputs. Type `s` and Enter there to press its stop button, and stop
the program with Ctrl+C to see it leave the outputs off.

## Your own equipment

Add `"dotelm/modbus": "1.0.0"` to the dependencies in `elm.json`, and say where the device is:

```elm
plc : Modbus.Device
plc =
    Modbus.device "192.168.1.10" 502 1
```

That is its address, its port (nearly always 502) and its unit. The example takes them from its `settings.json`, so that
another device needs no other program. Then read and write in the two functions that
`Control.run` takes ([control.md](control.md)):

```elm
read =
    Modbus.readInputRegisters plc 0 2

write outputs =
    Modbus.writeCoils plc 0 [ outputs.heater, outputs.inlet ]
```

| To use | Read | Write |
| --- | --- | --- |
| Outputs that are on or off (coils) | `readCoils` | `writeCoils` |
| Inputs that are on or off | `readInputs` | |
| Holding registers | `readRegisters` | `writeRegisters` |
| Input registers | `readInputRegisters` | |

- **Addresses count from 0.** A manual that says 40001 means register 0, and 40011 means register 10.
- **A register is 0 to 65535.** Use `Modbus.signed` for one that can be negative, such as a temperature.
- **Write what belongs together in one call.** Two calls are two messages, and the second can fail after the first.
- **Set the watchdog of the device.** It must switch its outputs off by itself when no message arrives. No program can do
  that when its computer or the cable fails.
- Modbus has no passwords and no encryption. Keep such equipment on a network of its own.

## When something fails

A call fails with a text that names the device and the reason, such as "it has no such address (exception 2)" or "no
answer within 5 seconds". `plc |> Modbus.waiting 500` waits half a second instead. The connection is then closed, and
the next call makes a new one. In a control program the limit of the scan is usually shorter than those 5 seconds, and
ends the scan first. The loop then makes the outputs safe and tries again ([control.md](control.md#trying-again)).

A write that fails may still have been done: the answer can be lost after the device did what it was told.

## A pattern for other protocols

Nothing in this library is .NET code. A library for another protocol over TCP can be made in the same way:

- `modbus.messages` describes the messages, close enough to the specification to compare them line by line.
  `dotelm messages` makes `Modbus/Messages.elm` from it ([messages.md](messages.md)).
- `Modbus.elm` is what programs use: ordinary tasks that can fail. It turns coils into `Bool`, refuses what Modbus cannot
  carry, and gives each refusal a text for people.
- `Connection.Kept.ask` sends a request and waits for the whole answer. It keeps the connection between calls, so no Elm
  value has to hold it.

`dotelm effects --project examples/modbus --main Main.main` lists where a program reaches the network.
