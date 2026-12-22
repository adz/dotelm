/// Runs the pretend tank at port 1502, and prints what is done to it.
module Example.Modbus.Program

open System
open System.Threading

[<EntryPoint>]
let main _ =
    use tank = new Device.Tank(1502)
    tank.Start()
    printfn "A pretend tank answers Modbus at 127.0.0.1:1502. Press s and Enter for its stop button, Ctrl+C to end."
    let mutable pressed = false
    let buttons =
        Thread(
            (fun () ->
                while Console.ReadLine() = "s" do
                    pressed <- not pressed
                    tank.Press pressed),
            IsBackground = true
        )
    buttons.Start()
    let word on = if on then "on" else "off"
    let mutable before = (false, false)
    while true do
        tank.Step()
        let now = (tank.Heater, tank.Inlet)
        if now <> before then
            printfn
                "level %d, temperature %d: heater %s, inlet %s"
                (tank.Register 0)
                (tank.Register 1)
                (word tank.Heater)
                (word tank.Inlet)
        before <- now
        Thread.Sleep 200
    0
