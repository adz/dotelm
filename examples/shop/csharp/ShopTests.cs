using System.Threading.Tasks;
using Example.Money;
using Example.Stock;
using Termacy.Elm;
using Termacy.Elm.Core;
using Xunit;
using Line = Record_count_name_pence<long, string, long>;

namespace Example.Shop.Tests;

/// <summary>Elm called like any other .NET code. Nothing has to be started first.</summary>
public class ShopTests
{
    static global::Shop.Order Order(params Line[] lines) => new global::Shop.Order.Order(ElmList<Line>.Of(lines));

    static readonly Line tea = new(2, "tea", 350),
        cake = new(1, "cake", 1250);
    static Currency Pounds => ((Maybe<Currency>.Just)Money.Money.Find("GBP")).Item0;

    [Fact]
    public void Functions_and_values()
    {
        Assert.Equal(1950, global::Shop.total(Order(tea, cake)));
        Assert.Equal(0, global::Shop.total(global::Shop.Order.Empty.Value));
        Assert.Equal(100, global::Shop.largest);
        Assert.Equal("2 lines, £19.50", global::Shop.describe(Pounds, Order(tea, cake)));
    }

    [Fact]
    public async Task Work_runs_with_the_services_it_is_given()
    {
        var checkout = global::Shop.checkout(Pounds, Order(tea, cake));
        var services = Services.None.With<IStock>(new Shelf([new("tea", 5), new("cake", 1)]));
        Assert.Equal(
            "2 lines, £19.50, leaving 3 and 0",
            ((Result<string, string>.Ok)await Work.Run(checkout, services)).Item0
        );
        Assert.Equal("too few of cake", ((Result<string, string>.Err)await Work.Run(checkout, services)).Item0);
    }

    [Fact]
    public void A_fault_names_the_place_in_Elm()
    {
        var fault = Assert.Throws<ElmFault>(() => global::Shop.total(Order(new Line(long.MaxValue, "tea", 2))));
        Assert.StartsWith("src/Shop.elm:", fault.Message);
        Assert.Contains("F001", fault.Message);
    }
}
