namespace Saas

open System
open FSharp.Wasm.Frame

type Status =
    | Active
    | Trial
    | Churned

/// A customer of the workspace's own product: what the data view shows.  `Since` and `Left` are months counted from the first month of the data (`Customers.firstYear`); `Left` is -1 for
/// a customer that has not gone.
type Customer =
    { Id: int
      Name: string
      Email: string
      Country: string
      Plan: PlanId
      Seats: int
      Status: Status
      Since: int
      Left: int }

/// What the dashboard says at a glance.
type Kpis =
    { /// the monthly recurring revenue of the last month, in cents
      Mrr: int64
      MrrBefore: int64
      Active: int
      Trials: int
      Churned: int
      /// the customers that left in the last month, in tenths of a percent of those that paid before it
      ChurnTenths: int }

/// The customers of the demo, made from a seed so that the same ones are on every page and in every test; and what is asked of them (sort, search, sums).
module Customers =

    let firstYear : int = 2024

    /// 36 months, 2024-01 to 2026-12.
    let months : int = 36

    let last : int = months - 1

    let monthLabel (m: int) : string = string (firstYear + m / 12) + "-" + (if m % 12 < 9 then "0" else "") + string (m % 12 + 1)

    let private firsts = [| "Northwind"; "Contoso"; "Fabrikam"; "Globex"; "Initech"; "Umbra"; "Hooli"; "Vandelay"; "Stark"; "Wayne"; "Tyrell"; "Acme"; "Soylent"; "Wonka"; "Gringotts"; "Oscorp" |]
    let private seconds = [| "Robotics"; "Logistics"; "Foods"; "Labs"; "Energy"; "Media"; "Textiles"; "Biotech"; "Freight"; "Studios"; "Marine"; "Optics"; "Paper"; "Cycles"; "Brewing"; "Systems" |]
    let private forms = [| "GmbH"; "Ltd"; "Inc"; "AG"; "BV"; "SAS"; "AB"; "LLC" |]
    let private countries = [| "Germany"; "United States"; "United Kingdom"; "France"; "Netherlands"; "Sweden"; "Spain"; "Canada"; "Ireland"; "Austria" |]

    /// The columns of the data view, after the name in the row header.
    let columns : string[] = [| "Plan"; "Status"; "Seats"; "MRR"; "Since"; "Country" |]

    let statusName (s: Status) : string =
        match s with
        | Active -> "Active"
        | Trial -> "Trial"
        | Churned -> "Churned"

    /// What a customer pays in a month: seats at the price of the plan, once it has paid (a trial and a customer that has gone pay nothing).
    let mrr (c: Customer) : int64 = if c.Status = Active then (Plans.find c.Plan).SeatCents * int64 c.Seats else 0L

    /// `count` customers made from `seed`: 2048 names are possible, so that no two of the first 2048 are the same.
    let make (count: int) (seed: uint32) : Customer[] =
        let mutable s = seed
        let next () =
            s <- s * 1664525u + 1013904223u
            int (s >>> 8)
        Array.init count (fun i ->
            let n = (i * 7919) % 2048
            let name = firsts.[n % 16] + " " + seconds.[n / 16 % 16] + " " + forms.[n / 256]
            let r1, r2, r3, r4 = next (), next (), next (), next ()
            let plan = (match r1 % 100 with | p when p < 45 -> Free | p when p < 83 -> Pro | _ -> Team)
            let seats = (match plan with | Free -> 1 + r2 % 3 | Pro -> 2 + r2 % 9 | Team -> 5 + r2 % 56)
            let fresh = r3 % 36
            let since = last - fresh * fresh / 36           // more customers joined lately than long ago
            let status, left =
                if plan <> Free && since >= last - 1 && r4 % 100 < 55 then Trial, -1
                elif since < last && r4 % 100 < 18 then Churned, since + 1 + r4 / 100 % (last - since)
                else Active, -1
            let slug = String(name.ToLowerInvariant().ToCharArray() |> Array.filter Char.IsLetter)
            { Id = i + 1; Name = name; Email = "billing@" + slug + ".example"; Country = countries.[r3 / 36 % 10]
              Plan = plan; Seats = seats; Status = status; Since = since; Left = left })

    /// What the customers pay in each of the months: a customer pays from the month it joined until the month it left (a trial pays nothing yet).
    let mrrSeries (cs: Customer[]) : int64[] =
        let change : int64[] = Array.zeroCreate (months + 1)
        for c in cs do
            if c.Status <> Trial then
                let amount = (Plans.find c.Plan).SeatCents * int64 c.Seats
                change.[c.Since] <- change.[c.Since] + amount
                if c.Left >= 0 then change.[c.Left] <- change.[c.Left] - amount
        let series : int64[] = Array.zeroCreate months
        let mutable sum = 0L
        for m in 0 .. months - 1 do
            sum <- sum + change.[m]
            series.[m] <- sum
        series

    let kpis (cs: Customer[]) : Kpis =
        let series = mrrSeries cs
        let count (f: Customer -> bool) = cs |> Array.filter f |> Array.length
        let paidBefore = count (fun c -> c.Status <> Trial && c.Plan <> Free && c.Since < last && (c.Left < 0 || c.Left >= last))
        let leftNow = count (fun c -> c.Plan <> Free && c.Left = last)
        { Mrr = series.[last]
          MrrBefore = series.[last - 1]
          Active = count (fun c -> c.Status = Active)
          Trials = count (fun c -> c.Status = Trial)
          Churned = count (fun c -> c.Status = Churned)
          ChurnTenths = if paidBefore = 0 then 0 else leftNow * 1000 / paidBefore }

    /// What a customer says in a column of the data view.
    let cell (c: Customer) (col: int) : string =
        match col with
        | 0 -> (Plans.find c.Plan).Name
        | 1 -> statusName c.Status
        | 2 -> string c.Seats
        | 3 -> if mrr c = 0L then "–" else Money.usd (mrr c)
        | 4 -> monthLabel c.Since
        | _ -> c.Country

    let private planRank (p: PlanId) : int =
        match p with
        | Free -> 0
        | Pro -> 1
        | Team -> 2

    let private statusRank (s: Status) : int =
        match s with
        | Active -> 0
        | Trial -> 1
        | Churned -> 2

    let private fail (r: Result<Table, string>) : Table = (match r with Ok t -> t | Error e -> failwith e)

    /// The customers as a table, one row each, in the order of `cs`: what the data view sorts, filters and exports.  `Row` is the place in `cs`; the plan and the status are ranks (the order
    /// the data view sorts them in), the name is also kept in capitals (`NameKey`: names are ordered without regard to case).
    let table (cs: Customer[]) : Table =
        fail (Table.make [ "Row", Ints(Array.init cs.Length int64)
                           "Id", Ints(cs |> Array.map (fun c -> int64 c.Id))
                           "Name", Texts(cs |> Array.map (fun c -> c.Name))
                           "NameKey", Texts(cs |> Array.map (fun c -> c.Name.ToUpperInvariant()))
                           "Email", Texts(cs |> Array.map (fun c -> c.Email.ToUpperInvariant()))
                           "Country", Texts(cs |> Array.map (fun c -> c.Country))
                           "Plan", Ints(cs |> Array.map (fun c -> int64 (planRank c.Plan)))
                           "Status", Ints(cs |> Array.map (fun c -> int64 (statusRank c.Status)))
                           "Seats", Ints(cs |> Array.map (fun c -> int64 c.Seats))
                           "Mrr", Ints(cs |> Array.map mrr)
                           "Since", Ints(cs |> Array.map (fun c -> int64 c.Since)) ])

    /// The columns of the data view in the table, by their place there.
    let private sortColumn (col: int) : string =
        match col with
        | 0 -> "Plan"
        | 1 -> "Status"
        | 2 -> "Seats"
        | 3 -> "Mrr"
        | 4 -> "Since"
        | _ -> "Country"

    /// The rows that the data view shows: the places in `cs` of the customers whose name or email has `query` in it and whose status is `status`, in the order of `sort` (a column and whether it
    /// goes up; none: by name).  The columns decide first, then the name, then the number of the customer; going down turns all of it round.
    let rows (cs: Customer[]) (query: string) (status: Status option) (sort: (int * bool) option) : int[] =
        let t = table cs
        let q = query.Trim().ToUpperInvariant()
        let name, email, st = Table.texts "NameKey" t, Table.texts "Email" t, Table.ints "Status" t
        let want = (match status with Some s -> int64 (statusRank s) | None -> -1L)
        let kept = t |> Table.filter (fun i -> (q = "" || name.[i].Contains q || email.[i].Contains q) && (want < 0L || st.[i] = want))
        let keys =
            match sort with
            | Some(col, up) -> let o = (if up then Asc else Desc) in [ sortColumn col, o; "NameKey", o; "Id", o ]
            | None -> [ "NameKey", Asc; "Id", Asc ]
        Table.ints "Row" (fail (Table.sortBy keys kept)) |> Array.map int

    /// The customers of the data view as a CSV file: the rows `rows` (the places in `cs` that the view shows now), the columns of the view, what the amounts say in cents.
    let csv (cs: Customer[]) (rows: int[]) : string =
        let all =
            fail (Table.make [ "Name", Texts(cs |> Array.map (fun c -> c.Name))
                               "Email", Texts(cs |> Array.map (fun c -> c.Email))
                               "Plan", Texts(cs |> Array.map (fun c -> (Plans.find c.Plan).Name))
                               "Status", Texts(cs |> Array.map (fun c -> statusName c.Status))
                               "Seats", Ints(cs |> Array.map (fun c -> int64 c.Seats))
                               "MRR cents", Ints(cs |> Array.map mrr)
                               "Since", Texts(cs |> Array.map (fun c -> monthLabel c.Since))
                               "Country", Texts(cs |> Array.map (fun c -> c.Country)) ])
        Table.toCsv (Table.take rows all)
