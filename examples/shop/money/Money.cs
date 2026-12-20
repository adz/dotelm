using System.Globalization;
using Termacy.Elm;
using Termacy.Elm.Core;

[assembly: ElmPackage("example/money@1.0.0")]

namespace Example.Money;

[ElmType("Money.Currency")]
public sealed class Currency(string symbol) : ElmValue
{
    public string Symbol => symbol;

    public override bool Same(ElmValue other, Equality work) => symbol == ((Currency)other).Symbol;

    public override void Show(Display to) => to.Text(symbol);
}

public static class Money
{
    [Elm("Money.currency")]
    public static Maybe<Currency> Find(string code) =>
        code switch
        {
            "GBP" => new Maybe<Currency>.Just(new("£")),
            "EUR" => new Maybe<Currency>.Just(new("€")),
            _ => Maybe<Currency>.Nothing.Value,
        };

    [Elm("Money.write")]
    public static string Write(Currency currency, long hundredths) =>
        currency.Symbol + (hundredths / 100m).ToString("N2", CultureInfo.InvariantCulture);
}
