/// Elm called like any other .NET code. Nothing has to be started first.
module Example.Shop.Tests.ShopTests

open Example.Money
open Example.Stock
open DotElm
open DotElm.Core
open Xunit

let private order lines =
    new Shop.Order.Order(
        ElmList.Of [|
            for name, pence, count in lines -> Record_count_name_pence<int64, string, int64>(count, name, pence)
        |]
    )
    :> Shop.Order
let private pounds = lazy (Money.Find "GBP" :?> Maybe<Currency>.Just).Item0
let private basket = [ "tea", 350L, 2L; "cake", 1250L, 1L ]

[<Fact>]
let ``functions and values`` () =
    Assert.Equal(1950L, Shop.total (order basket))
    Assert.Equal(0L, Shop.total Shop.Order.Empty.Value)
    Assert.Equal(100L, Shop.largest)
    Assert.Equal("2 lines, £19.50", Shop.describe (pounds.Value, order basket))

[<Fact>]
let ``a record has the name and the fields of its type alias`` () =
    Assert.Equal(700L, Shop.cost (Shop.Line(name = "tea", pence = 350L, count = 2L)))
    let cake = Shop.Line(name = "cake", pence = 1250L, count = 1L)
    Assert.Equal(1250L, Shop.cost cake)
    let dearest = (Shop.dearest (order basket) :?> Maybe<_>.Just).Item0
    Assert.Equal("cake", dearest.name)
    let line = Shop.Line.op_Implicit dearest
    Assert.Equal(("cake", 1250L, 1L), (line.name, line.pence, line.count))

[<Fact>]
let ``work runs with the services it is given`` () = task {
    let services = Services.None.With<IStock>(Shelf [ "tea", 5L; "cake", 1L ])
    let! first = Work.Run(Shop.checkout (pounds.Value, order basket), services)
    Assert.Equal("Ok \"2 lines, £19.50, leaving 3 and 0\"", Display.Of first)
    let! second = Work.Run(Shop.checkout (pounds.Value, order basket), services)
    Assert.Equal("Err \"too few of cake\"", Display.Of second)
}

[<Fact>]
let ``equal orders are equal, whoever made them`` () =
    Assert.True(Equality.Equal(order basket, order basket, "", 0L))
    Assert.False(Equality.Equal(order basket, order basket.Tail, "", 0L))
