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

Run `dotelm install dotelm/modbus`, and say where the device is:

```elm
plc : Modbus.Device
plc =
    Modbus.device "192.168.1.10" 502 1
```

That is its address, its port (nearly always 502) and its unit. The example takes them from its `settings.json`, so that
another device needs no other program.

Write each address once, beside its name:

```elm
level =
    Modbus.inputRegister "level" 0

heater =
    Modbus.coil "heater" 0

inlet =
    Modbus.coil "inlet" 1
```

| The equipment calls it | Use | Read | Write |
| --- | --- | --- | --- |
| Coil: an output that is on or off | `Modbus.coil` | with `Modbus.asInput` | yes |
| Discrete input: a switch | `Modbus.input` | yes | |
| Holding register | `Modbus.register` | with `Modbus.asInput` | yes |
| Input register: a measurement | `Modbus.inputRegister` | yes | |

Then use only the names. `Control.run` ([control.md](control.md)) takes the two functions:

```elm
read =
    Modbus.map2 together level temperature
        |> Modbus.read plc

together newLevel newTemperature =
    { level = newLevel, temperature = newTemperature }

write outputs =
    Modbus.write plc
        [ heater |> Modbus.set outputs.heater
        , inlet |> Modbus.set outputs.inlet
        ]
```

- **`Modbus.map2` to `map5` read several values together.** Neighbouring addresses of one kind travel in one request.
  Several requests go one after the other, so what they bring can be some milliseconds apart.
- **`Modbus.write` is one request, so the device gets all of it or none.** Outputs that are not neighbours are refused
  before anything is sent. `Modbus.writeInParts` writes them one after the other; when it fails, some may be written.
- **`Modbus.map` changes a value as it is read**, such as `Modbus.map Modbus.signed` for a temperature below zero.
- **A failure says the name:** `level (input register 0): Modbus reading 1 from 0 at 192.168.1.10:502: it has no such
  address (exception 2)`.
- **A wrong number in the table is not found** until you try it on the equipment.

`examples/modbus/src/Plc.elm` is the whole table of the tank.

What to know about Modbus itself:

- **Addresses count from 0.** A manual that says 40001 means register 0, and 40011 means register 10.
- **A register is 0 to 65535.** Use `Modbus.signed` for one that can be negative, such as a temperature.
- **Set the watchdog of the device.** It must switch its outputs off by itself when no message arrives. No program can
  do that when its computer or the cable fails.
- **For addresses that are worked out while the program runs,** `readRegisters`, `writeCoils` and the like take an
  address and a count or a list.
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
- `Modbus.elm` is what programs use: ordinary tasks that can fail. It turns coils into `Bool`, refuses what Modbus
  cannot carry, and gives each refusal a text for people.
- `Connection.Kept.ask` sends a request and waits for the whole answer. It keeps the connection between calls, so no Elm
  value has to hold it.

`dotelm effects --project examples/modbus --main Main.main` lists where a program reaches the network.
