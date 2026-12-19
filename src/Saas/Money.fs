namespace Saas

/// The demo has one currency (US dollars), because it has no exchange; the amounts and their text are `FSharp.Wasm.Data.Money`, whole minor units in an int64, never a float:
/// a price times a number of seats is exact.  What stays here is the vocabulary of this application: dollars from cents, and the share and the change a card says.
module Money =
    let private ofCents (cents: int64) : FSharp.Wasm.Data.Money = FSharp.Wasm.Data.Money.ofMinor FSharp.Wasm.Data.Currency.usd cents

    /// `$1,234.50`, `-$3.00`: the same text in every host (no culture is asked).
    let usd (cents: int64) : string = FSharp.Wasm.Data.Money.format (ofCents cents)

    /// A sum as a card shows it: `$842`, `$12.4k`, `$1.2M`.  Truncated, never rounded up: a card does not claim more than there is.
    let compact (cents: int64) : string = FSharp.Wasm.Data.Money.compact (ofCents cents)

    /// A share from tenths of a percent: `3.4%`.
    let percent (tenths: int) : string = string (abs tenths / 10) + "." + string (abs tenths % 10) + "%"

    /// A change as a card says it, from tenths of a percent: `+4.2%`, `-0.5%`, `0.0%`.
    let percentChange (tenths: int) : string =
        (if tenths > 0 then "+" elif tenths < 0 then "-" else "") + percent tenths
