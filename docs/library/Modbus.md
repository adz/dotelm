# Modbus

In the package dotelm/modbus. To use it: `dotelm install dotelm/modbus`

Reads and writes equipment that speaks Modbus TCP: PLCs, I/O modules, drives and meters.

Addresses count from 0, as they travel. A manual that says 40001 means register 0, and 40011 register 10.

The connection is made when it is first needed and kept. After a failure the next call makes a new one. Calls to one
device take turns. A device that does not answer within 5 seconds is a failure.


## Names for addresses

Write each address once, beside its name, and use the names everywhere else:

    heater =
        Modbus.coil "heater" 0

    level =
        Modbus.inputRegister "level" 0

An input can only be read. The name in quotes is the one in messages about failures.

## Device

```elm
type Device
```

## device

```elm
device : String -> Int -> Int -> Device
```

`device "192.168.1.10" 502 1` is unit 1 at that address. The port is nearly always 502. A device with an address of
its own usually takes any unit; behind a gateway the unit says which one is meant.

## waiting

```elm
waiting : Int -> Device -> Device
```

The device, with another time to wait for each answer, in milliseconds: `plc |> Modbus.waiting 500`.

## Input

```elm
type alias Input a =
    Tags.Input a
```

Something to read, or several things together.

## input

```elm
input : String -> Int -> Input Bool
```

An input that is on or off, such as a switch: `Modbus.input "stop button" 0`.

## inputRegister

```elm
inputRegister : String -> Int -> Input Int
```

An input register, such as a measurement. Use `Modbus.map Modbus.signed` for one that can be negative.

## Output

```elm
type alias Output a =
    Tags.Output a
```

Something to write, which can be read back too.

## coil

```elm
coil : String -> Int -> Output Bool
```

An output that is on or off: `Modbus.coil "heater" 0`.

## register

```elm
register : String -> Int -> Output Int
```

A holding register: `Modbus.register "speed" 10`. It takes -32768 to 65535, and is read as 0 to 65535.

## asInput

```elm
asInput : Output a -> Input a
```

An output as something to read. Much equipment keeps its measurements in holding registers:
`Modbus.register "pressure" 20 |> Modbus.asInput`.

## read

```elm
read : Device -> Input a -> Task String a
```

Reads all of an input. Neighbouring addresses of one kind travel in one request. Several requests go one after the
other, so what they bring can be some milliseconds apart.

## map

```elm
map : (a -> b) -> Input a -> Input b
```

Changes what is read, as in `Modbus.inputRegister "temperature" 1 |> Modbus.map Modbus.signed`.

## map2

```elm
map2 : (a -> b -> value) -> Input a -> Input b -> Input value
```

Two inputs together, read with as few requests as there can be.

## map3

```elm
map3 : (a -> b -> c -> value) -> Input a -> Input b -> Input c -> Input value
```

Three inputs together:

    inputs =
        Modbus.map3 together level temperature stop

    together newLevel newTemperature isPressed =
        { level = newLevel, temperature = newTemperature, stopPressed = isPressed }

## map4

```elm
map4 : (a -> b -> c -> d -> value) -> Input a -> Input b -> Input c -> Input d -> Input value
```

Four inputs together.

## map5

```elm
map5 : (a -> b -> c -> d -> e -> value) -> Input a -> Input b -> Input c -> Input d -> Input e -> Input value
```

Five inputs together. For more, put some into a record of their own first.

## Setting

```elm
type alias Setting =
    Tags.Setting
```

What an output shall be.

## set

```elm
set : a -> Output a -> Setting
```

`heater |> Modbus.set True`.

## write

```elm
write : Device -> List Setting -> Task String ()
```

Writes all settings in one request, so the device gets all of them or none:

    Modbus.write plc
        [ heater |> Modbus.set outputs.heater
        , inlet |> Modbus.set outputs.inlet
        ]

It fails and sends nothing when their addresses are not neighbours of one kind, or when two of them have the same one.

## writeInParts

```elm
writeInParts : Device -> List Setting -> Task String ()
```

Writes settings with as many requests as they need, one after the other: coils first, then registers, each in the
order of their addresses. When one fails, those before it stay written.

## readCoils

```elm
readCoils : Device -> Int -> Int -> Task String (List Bool)
```

Outputs that are on or off, as they are now: `readCoils plc address count`, at most 2000.

## readInputs

```elm
readInputs : Device -> Int -> Int -> Task String (List Bool)
```

Inputs that are on or off, such as switches: at most 2000.

## readRegisters

```elm
readRegisters : Device -> Int -> Int -> Task String (List Int)
```

Holding registers, which can be written too: at most 125, each from 0 to 65535.

## readInputRegisters

```elm
readInputRegisters : Device -> Int -> Int -> Task String (List Int)
```

Input registers, such as measurements: at most 125, each from 0 to 65535.

## writeCoils

```elm
writeCoils : Device -> Int -> List Bool -> Task String ()
```

Sets outputs from an address on, all in one request: at most 1968.

## writeRegisters

```elm
writeRegisters : Device -> Int -> List Int -> Task String ()
```

Sets holding registers from an address on, all in one request: at most 123, each from -32768 to 65535.

## signed

```elm
signed : Int -> Int
```

A register as a number that can be negative: `signed 65535` is -1.
