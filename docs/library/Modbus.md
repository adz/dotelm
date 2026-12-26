# Modbus

In the package dotelm/modbus. To use it: `dotelm install dotelm/modbus`

Reads and writes equipment that speaks Modbus TCP: PLCs, I/O modules, drives and meters.

Addresses count from 0, as they travel. A manual that says 40001 means register 0, and 40011 register 10.

The connection is made when it is first needed and kept. After a failure the next call makes a new one. Calls to one
device take turns. A device that does not answer within 5 seconds is a failure.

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
