namespace Saas

open System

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

    let private contains (text: string) (part: string) : bool = text.IndexOf(part, StringComparison.OrdinalIgnoreCase) >= 0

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

    let private byName (a: Customer) (b: Customer) : int =
        let c = String.Compare(a.Name, b.Name, StringComparison.OrdinalIgnoreCase)
        if c <> 0 then c else compare a.Id b.Id

    /// The order of the rows: by a column (the money by the amount, the months by their number, not by their text), and by name where it does not decide.
    let private compareBy (col: int) (a: Customer) (b: Customer) : int =
        let c =
            match col with
            | 0 -> compare (planRank a.Plan) (planRank b.Plan)
            | 1 -> compare (statusRank a.Status) (statusRank b.Status)
            | 2 -> compare a.Seats b.Seats
            | 3 -> compare (mrr a) (mrr b)
            | 4 -> compare a.Since b.Since
            | _ -> String.Compare(a.Country, b.Country, StringComparison.Ordinal)
        if c <> 0 then c else byName a b

    /// The rows that the data view shows: the places in `cs` of the customers whose name or email has `query` in it and whose status is `status`, in the order of `sort` (a column and whether it
    /// goes up; none: by name).
    let rows (cs: Customer[]) (query: string) (status: Status option) (sort: (int * bool) option) : int[] =
        let q = query.Trim()
        let kept = [| for i in 0 .. cs.Length - 1 do if (q = "" || contains cs.[i].Name q || contains cs.[i].Email q) && (Option.isNone status || status = Some cs.[i].Status) then i |]
        match sort with
        | Some(col, true) -> kept |> Array.sortWith (fun x y -> compareBy col cs.[x] cs.[y])
        | Some(col, false) -> kept |> Array.sortWith (fun x y -> compareBy col cs.[y] cs.[x])
        | None -> kept |> Array.sortWith (fun x y -> byName cs.[x] cs.[y])
