module TankChecks exposing (safeIsOff)

import Tank


safeIsOff : Bool
safeIsOff =
    not Tank.safe.heater && not Tank.safe.inlet
