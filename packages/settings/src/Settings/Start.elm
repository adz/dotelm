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
program =
    pure "It only describes a program, and nothing of it happens before that runs"


int : String -> Values -> Int
int =
    pure


float : String -> Values -> Float
float =
    pure


bool : String -> Values -> Bool
bool =
    pure


string : String -> Values -> String
string =
    pure


maybeInt : String -> Values -> Maybe Int
maybeInt =
    pure


maybeFloat : String -> Values -> Maybe Float
maybeFloat =
    pure


maybeBool : String -> Values -> Maybe Bool
maybeBool =
    pure


maybeString : String -> Values -> Maybe String
maybeString =
    pure
