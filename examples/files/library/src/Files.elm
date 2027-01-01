foreign module Files exposing
    ( Failure
    , Names
    , Reader
    , attributes
    , closeReader
    , combine
    , distinct
    , exists
    , extension
    , failureCode
    , failureMessage
    , failureName
    , files
    , join
    , larger
    , lookUp
    , merged
    , names
    , readLine
    , readText
    , reader
    , same
    , toInt
    , topName
    , variable
    , writeText
    )

{-| Written by `dotelm bind` from files.bind.json. Change the list and run it again instead of editing this file.

Not bound:

  - `tryParse`, System.Int32.TryParse(System.String, System.Int32&): result is passed by reference.

-}

import Task exposing (Task)


{-| What a .NET method threw: the exception's full type name, its `HResult` and its message.
-}
type Failure


{-| A System.IO.StringReader.
-}
type Reader


{-| A System.Collections.Generic.Stack<System.String>.
-}
type Names


failureName : Failure -> String
failureName =
    pure


failureCode : Failure -> Int
failureCode =
    pure


failureMessage : Failure -> String
failureMessage =
    pure


{-| System.IO.Path.Combine(System.String, System.String)
-}
combine : String -> String -> Result Failure String
combine =
    pure


{-| System.IO.Path.GetExtension(System.String)
-}
extension : Maybe String -> Result Failure (Maybe String)
extension =
    pure


{-| Example.Files.DecimalInteger.Parse(System.String)
-}
toInt : String -> Result Failure Int
toInt =
    pure


{-| System.Math.Max(System.Int64, System.Int64)
-}
larger : Int -> Int -> Int
larger =
    pure


{-| System.IO.File.ReadAllTextAsync(System.String, System.Threading.CancellationToken)
-}
readText : String -> Task Failure String


{-| System.IO.File.WriteAllTextAsync(System.String, System.String, System.Threading.CancellationToken)
-}
writeText : String -> Maybe String -> Task Failure ()


{-| System.IO.File.Exists
-}
exists : Maybe String -> Task Failure Bool


{-| System.IO.Directory.EnumerateFiles(System.String)
-}
files : String -> Task Failure (List String)


{-| System.String.Join(System.String, System.Collections.Generic.IEnumerable<System.String>)
-}
join : Maybe String -> List (Maybe String) -> Result Failure String
join =
    pure "It only reads the list and the texts in it"


{-| System.IO.File.GetAttributes(System.String)

A FileAttributes is one of these names, or for flags several with commas between:
None, ReadOnly, Hidden, System, Directory,
Archive, Device, Normal, Temporary, SparseFile,
ReparsePoint, Compressed, Offline, NotContentIndexed, Encrypted,
IntegrityStream, NoScrubData

-}
attributes : String -> Task Failure String


{-| System.String.Equals(System.String, System.String, System.StringComparison)

A StringComparison is one of these names, or for flags several with commas between:
CurrentCulture, CurrentCultureIgnoreCase, InvariantCulture, InvariantCultureIgnoreCase, Ordinal,
OrdinalIgnoreCase

-}
same : Maybe String -> Maybe String -> String -> Task Failure Bool


{-| System.Linq.Enumerable.Distinct<System.String>(System.Collections.Generic.IEnumerable<System.String>)
-}
distinct : List (Maybe String) -> Result Failure (List String)
distinct =
    pure "The names are read at once, into a list of Elm"


{-| System.Linq.Enumerable.ToDictionary<System.String, System.Int32>(
  System.Collections.Generic.IEnumerable<System.Collections.Generic.KeyValuePair<System.String, System.Int32>>)
-}
merged : List ( String, Int ) -> Result Failure (List ( String, Int ))
merged =
    pure "The new dictionary is read at once, into a list of Elm"


{-| System.Collections.Generic.CollectionExtensions.GetValueOrDefault<System.String, System.Int64>(
  System.Collections.Generic.IReadOnlyDictionary<System.String, System.Int64>,
   System.String)
-}
lookUp : List ( String, Int ) -> String -> Result Failure Int
lookUp =
    pure "The dictionary is made from a list of Elm for this call alone"


{-| System.Collections.Generic.Stack<System.String>..ctor(System.Collections.Generic.IEnumerable<System.String>)
-}
names : List (Maybe String) -> Task Failure Names


{-| System.Collections.Generic.Stack<System.String>.Peek
-}
topName : Names -> Task Failure String


{-| System.Environment.GetEnvironmentVariable(System.String)
-}
variable : String -> Task Failure (Maybe String)


{-| System.IO.StringReader..ctor(System.String)
-}
reader : String -> Task Failure Reader


{-| System.IO.StringReader.ReadLine
-}
readLine : Reader -> Task Failure (Maybe String)


{-| System.IO.StringReader.Dispose()
-}
closeReader : Reader -> Task Failure ()
