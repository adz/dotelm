/// Elm called like any other .NET code. Nothing has to be started first.
module Example.Shop.Tests.ShopTests

open Example.Money
open Example.Stock
open Termacy.Elm
open Termacy.Elm.Core
open Xunit

let private order lines =
    new Shop.Order.Order(
        ElmList.Of
            [| for name, pence, count in lines -> Record_count_name_pence<int64, string, int64>(count, name, pence) |]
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
let ``work runs with the services it is given`` () =
    task {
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
