/// What .NET code hands in is not proved, so the functions that it can call check their rules.
module DotElm.Tests.BorderTests

open System
open System.IO
open System.Reflection
open DotElm.Cli
open DotElm.Cli.Host
open DotElm
open DotElm.Core
open DotElm.Tests.Libraries
open Xunit

let private shop =
    """module Shop exposing
    ( Line, Meter, Order(..), careless, cost, costs, counts, down, first, half, litres, meter, ordered )


type alias Line =
    invariant line -> line.count >= 1
    { count : Int, name : String }


type Order
    = Empty
    | Order (List Line)


type Meter =
    invariant (Meter value) -> value >= 0
    | Meter Int


meter : Int -> Meter
meter value =
    Meter (max 0 value)


litres : Meter -> Int
litres (Meter value) =
    value


cost : Line -> Int
cost line =
    line.count


costs : List Line -> Int
costs lines =
    List.length lines


ordered : Int -> Order -> Int
ordered more order =
    case order of
        Empty ->
            more

        Order lines ->
            more + List.length lines


counts : Line -> Int
counts =
    .count


half : Int -> Int
half number =
    requires number >= 2
    number // 2


{-| No proof was asked for here, so this shows that a call from Elm goes to the function itself.
-}
careless : Int -> Int
careless number =
    half number


down : Int -> Int
down number =
    requires number >= 0
    if number == 0 then
        0

    else
        down (number - 1)


first : a -> List a -> a
first other items =
    requires List.length items <= 3
    List.head items |> Maybe.withDefault other
"""

/// The class `Shop` of that program, as .NET code sees it.
let private shopClass =
    lazy
        (quickCompiler.Force() |> ignore
         let folder = Directory.CreateTempSubdirectory "dotelm-border"
         try
             let path = Path.Combine(folder.FullName, "src", "Shop.elm")
             Directory.CreateDirectory(Path.GetDirectoryName path) |> ignore
             File.WriteAllText(path, shop)
             let sources = Project.sources folder.FullName |> Host.run |> Result.defaultWith (string >> failwith)
             let image =
                 Assembled.build id "Program" folder.FullName Libraries.own sources Assembled.Call
                 |> Result.defaultWith (Diagnostics.text >> failwith)
             Assert.Empty(Generated.verify image)
             (Generated.Running image).Assembly.GetType "Shop"
         finally
             folder.Delete true)

let private line (count: int64) =
    Activator.CreateInstance(
        shopClass.Value.Assembly.GetType("Record_count_name").MakeGenericType(typeof<int64>, typeof<string>),
        count,
        "tea"
    )

let private lines (counts: int64 list) =
    let items = [| for count in counts -> line count |]
    let kind = (line 1L).GetType()
    let given = Array.CreateInstance(kind, items.Length)
    items.CopyTo(given, 0)
    typedefof<ElmList<_>>.MakeGenericType(kind).GetMethod("Of", [| given.GetType() |]).Invoke(null, [| given |])

let private order counts =
    Activator.CreateInstance(shopClass.Value.GetNestedType("Order").GetNestedType("Order"), lines counts)

let private call (name: string) (arguments: obj list) =
    let found = shopClass.Value.GetMethod name
    let found = if found.IsGenericMethod then found.MakeGenericMethod typeof<int64> else found
    try
        found.Invoke(null, List.toArray arguments)
    with :? TargetInvocationException as error ->
        raise error.InnerException

let private refused rule name arguments =
    let fault = Assert.Throws<ElmFault>(Action(fun () -> call name arguments |> ignore))
    Assert.Contains("F010", fault.Message)
    Assert.Contains("src/Shop.elm", fault.Message)
    Assert.Contains($"Shop.{name}", fault.Message)
    Assert.Contains(rule, fault.Message)
    Assert.Contains("Give it a value that keeps this rule.", fault.Message)

[<Fact>]
let ``a value that breaks a rule is refused when .NET hands it in`` () =
    refused "Line.invariant1 of line" "cost" [ line 0L ]
    refused "Line" "costs" [ lines [ 1L; 2L; -1L ] ]
    refused "the invariants inside Order of order" "ordered" [ 5L; order [ 1L; 0L ] ]
    refused "Line" "counts" [ line -3L ]
    refused "number >= 2" "half" [ 1L ]
    refused "number >= 0" "down" [ -1L ]
    refused "List.length items <= 3" "first" [ 0L; ElmList<int64>.Of [| 1L; 2L; 3L; 4L |] ]

[<Fact>]
let ``a value that keeps the rules goes through`` () =
    let given name arguments = unbox<int64> (call name arguments)
    Assert.Equal(1L, given "cost" [ line 1L ])
    Assert.Equal(3L, given "costs" [ lines [ 1L; 2L; 3L ] ])
    Assert.Equal(7L, given "ordered" [ 5L; order [ 1L; 9L ] ])
    Assert.Equal(4L, given "counts" [ line 4L ])
    Assert.Equal(4L, given "half" [ 8L ])
    Assert.Equal(0L, given "down" [ 100_000L ])
    Assert.Equal(1L, given "first" [ 0L; ElmList<int64>.Of [| 1L; 2L |] ])

[<Fact>]
let ``a call from Elm is proved and not checked again`` () = Assert.Equal(0L, unbox<int64> (call "careless" [ 1L ]))

/// Otherwise .NET could make a meter below zero, which no function of the module gives.
[<Fact>]
let ``a constructor that a module hides is hidden from .NET as well`` () =
    let constructors (name: string) = shopClass.Value.GetNestedType(name).GetNestedType(name).GetConstructors().Length
    Assert.Equal((0, 1), (constructors "Meter", constructors "Order"))
    Assert.Equal(5L, unbox<int64> (call "litres" [ call "meter" [ 5L ] ]))
