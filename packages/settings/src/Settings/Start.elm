foreign module Settings.Start exposing
    ( Program
    , Values
    , bool
    , float
    , int
    , maybeBool
    , maybeFloat
    , maybeInt
    , maybeString
    , program
    , string
    )

{-| What the compiler calls when `main` takes a record. A program says only `main : Settings -> Task String ()`.
-}


type Program


type Values


{-| Reads the settings with these names and kinds, such as `stopPort : Int`, and runs what is made from them.
-}
program : List String -> (Values -> program) -> Program


int : String -> Values -> Int


float : String -> Values -> Float


bool : String -> Values -> Bool


string : String -> Values -> String


maybeInt : String -> Values -> Maybe Int


maybeFloat : String -> Values -> Maybe Float


maybeBool : String -> Values -> Maybe Bool


maybeString : String -> Values -> Maybe String
