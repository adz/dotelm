foreign module Files exposing
    ( Failure
    , Reader
    , failureCode
    , failureMessage
    , failureName
    , combine
    , extension
    , toInt
    , larger
    , readText
    , writeText
    , exists
    , files
    , join
    , variable
    , reader
    , readLine
    , closeReader
    )

{-| Written by `dotelm bind` from files.bind.json. Change the list and run it again instead of editing this file.

Not bound:

  - `tryParse`, System.Int32.TryParse(System.String, System.Int32&): result is passed by reference.
-}

import Task exposing (Task)


{-| What a .NET method threw: the exception's full type name, its `HResult` and its message.
-}
type Failure


{-| A System.IO.StringReader. -}
type Reader


failureName : Failure -> String
failureCode : Failure -> Int
failureMessage : Failure -> String


{-| System.IO.Path.Combine(System.String, System.String) -}
combine : String -> String -> Result Failure String


{-| System.IO.Path.GetExtension(System.String) -}
extension : Maybe String -> Result Failure (Maybe String)


{-| System.Int32.Parse(System.String) -}
toInt : String -> Result Failure Int


{-| System.Math.Max(System.Int64, System.Int64) -}
larger : Int -> Int -> Int


{-| System.IO.File.ReadAllTextAsync(System.String, System.Threading.CancellationToken) -}
readText : String -> Task Failure String


{-| System.IO.File.WriteAllTextAsync(System.String, System.String, System.Threading.CancellationToken) -}
writeText : String -> Maybe String -> Task Failure ()


{-| System.IO.File.Exists -}
exists : Maybe String -> Task Failure Bool


{-| System.IO.Directory.EnumerateFiles(System.String) -}
files : String -> Task Failure (List String)


{-| System.String.Join(System.String, System.Collections.Generic.IEnumerable<System.String>) -}
join : Maybe String -> List (Maybe String) -> Result Failure String


{-| System.Environment.GetEnvironmentVariable(System.String) -}
variable : String -> Task Failure (Maybe String)


{-| System.IO.StringReader..ctor(System.String) -}
reader : String -> Task Failure Reader


{-| System.IO.StringReader.ReadLine -}
readLine : Reader -> Task Failure (Maybe String)


{-| System.IO.StringReader.Dispose() -}
closeReader : Reader -> Task Failure ()
