namespace Saas

open FSharp.Wasm.Frame

/// Money is whole cents in an int64, never a float: a price times a number of seats is exact.  One currency (US dollars), because the demo has no exchange.
module Money =

    /// `$1,234.50`, `-$3.00`: the same text in every host (no culture is asked).
    let usd (cents: int64) : string = (if cents < 0L then "-$" else "$") + Format.amount (float (abs cents) / 100.0)

    /// A sum as a card shows it: `$842`, `$12.4k`, `$1.2M`.  Truncated, never rounded up: a card does not claim more than there is.
    let compact (cents: int64) : string =
        let dollars = abs cents / 100L
        let scaled (unit: int64) (suffix: string) =
            let tenths = dollars * 10L / unit
            string (tenths / 10L) + (if tenths % 10L = 0L then "" else "." + string (tenths % 10L)) + suffix
        (if cents < 0L then "-$" else "$")
        + (if dollars < 1000L then string dollars elif dollars < 1000000L then scaled 1000L "k" else scaled 1000000L "M")

    /// A share from tenths of a percent: `3.4%`.
    let percent (tenths: int) : string = string (abs tenths / 10) + "." + string (abs tenths % 10) + "%"

    /// A change as a card says it, from tenths of a percent: `+4.2%`, `-0.5%`, `0.0%`.
    let percentChange (tenths: int) : string =
        (if tenths > 0 then "+" elif tenths < 0 then "-" else "") + percent tenths
