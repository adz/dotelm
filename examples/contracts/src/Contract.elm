module Contract exposing (Contract, for1, for2, for3, for4)


type Contract
    = Contract


for1 : (a -> r) -> { requires : a -> Bool, ensures : a -> r -> Bool } -> Contract
for1 _ _ =
    Contract


for2 : (a -> b -> r) -> { requires : a -> b -> Bool, ensures : a -> b -> r -> Bool } -> Contract
for2 _ _ =
    Contract


for3 : (a -> b -> c -> r) -> { requires : a -> b -> c -> Bool, ensures : a -> b -> c -> r -> Bool } -> Contract
for3 _ _ =
    Contract


for4 : (a -> b -> c -> d -> r) -> { requires : a -> b -> c -> d -> Bool, ensures : a -> b -> c -> d -> r -> Bool } -> Contract
for4 _ _ =
    Contract
