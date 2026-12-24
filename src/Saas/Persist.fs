namespace Saas

open FSharp.Wasm.Data
open FSharp.Wasm.Store

/// What a person set and bought, and what stays when they go (a server keeps it): the switches of the settings page and the subscription.
type Settings = { Dark: bool; ProductEmails: bool; WeeklyDigest: bool; Subscription: Subscription }

/// A change of the customers since the seed they started from: a customer that was made or changed, or one that was removed.  The seed is the demo's (a real host has none), so what is kept
/// is what differs from it, one record for each customer, which is the shape of a table of a database.
type Change =
    | Put of Customer
    | Drop of int

/// How the product's data is written down: the settings as one versioned document, each changed customer as a document of its own under `customers/<id>` (`Repository`).  The names in the
/// documents are our own and not the labels of the page, so that renaming a label does not make a saved workspace unreadable.
module Persist =

    let private planName (p: PlanId) : string = match p with Free -> "free" | Pro -> "pro" | Team -> "team"
    let private planOf (s: string) : PlanId option = match s with "free" -> Some Free | "pro" -> Some Pro | "team" -> Some Team | _ -> None
    let private cadenceName (c: Cadence) : string = match c with Monthly -> "monthly" | Yearly -> "yearly"
    let private cadenceOf (s: string) : Cadence option = match s with "monthly" -> Some Monthly | "yearly" -> Some Yearly | _ -> None
    let private statusName (s: Status) : string = match s with Active -> "active" | Trial -> "trial" | Churned -> "churned"
    let private statusOf (s: string) : Status option = match s with "active" -> Some Active | "trial" -> Some Trial | "churned" -> Some Churned | _ -> None

    // ── settings ──

    let settingsKind : string = "saas.settings"
    let version : int = 1

    let encodeSettings (s: Settings) : string =
        Envelope.wrap settingsKind version
            (JObj [ "dark", JBool s.Dark; "productEmails", JBool s.ProductEmails; "weeklyDigest", JBool s.WeeklyDigest
                    "plan", JStr(planName s.Subscription.Plan); "cadence", JStr(cadenceName s.Subscription.Cadence) ])

    /// The settings of a saved text, or why it is none.  A switch that is missing keeps what a new workspace has.
    let decodeSettings (text: string) : Result<Settings, string> =
        match Envelope.unwrap settingsKind version text with
        | Error e -> Error e
        | Ok(_, j) ->
            match planOf (Json.stringOr "plan" "" j), cadenceOf (Json.stringOr "cadence" "" j) with
            | Some plan, Some cadence ->
                Ok { Dark = Json.boolOr "dark" true j; ProductEmails = Json.boolOr "productEmails" true j; WeeklyDigest = Json.boolOr "weeklyDigest" false j
                     Subscription = { Plan = plan; Cadence = cadence } }
            | _ -> Error "the plan or the way it is billed is not one that this product knows"

    // ── customers ──

    let customerKind : string = "saas.customer"

    let private customerJson (c: Customer) : Json =
        JObj [ "id", JNum(float c.Id); "name", JStr c.Name; "email", JStr c.Email; "country", JStr c.Country; "plan", JStr(planName c.Plan)
               "seats", JNum(float c.Seats); "status", JStr(statusName c.Status); "since", JNum(float c.Since); "left", JNum(float c.Left) ]

    let private customerOf (j: Json) : Result<Customer, string> =
        match planOf (Json.stringOr "plan" "" j), statusOf (Json.stringOr "status" "" j) with
        | Some plan, Some status ->
            let since, left = Json.intOr "since" 0 j, Json.intOr "left" -1 j
            if Json.intOr "id" 0 j <= 0 then Error "a customer has a number"
            elif since < 0 || since >= Customers.months || left >= Customers.months then Error "a month of the customer is outside the data"
            elif Json.intOr "seats" 0 j < 1 then Error "a customer has at least one seat"
            else
                Ok { Id = Json.intOr "id" 0 j; Name = Json.stringOr "name" "" j; Email = Json.stringOr "email" "" j; Country = Json.stringOr "country" "" j
                     Plan = plan; Seats = Json.intOr "seats" 0 j; Status = status; Since = since; Left = left }
        | _ -> Error "the plan or the status of a customer is not one that this product knows"

    let idOf (c: Change) : int = match c with Put x -> x.Id | Drop id -> id

    let encodeChange (c: Change) : string =
        Envelope.wrap customerKind version
            (match c with
             | Put x -> JObj [ "op", JStr "upsert"; "customer", customerJson x ]
             | Drop id -> JObj [ "op", JStr "remove"; "id", JNum(float id) ])

    let decodeChange (text: string) : Result<Change, string> =
        match Envelope.unwrap customerKind version text with
        | Error e -> Error e
        | Ok(_, j) ->
            match Json.stringOr "op" "" j with
            | "upsert" -> (match Json.field "customer" j with Some c -> customerOf c |> Result.map Put | None -> Error "an upsert has a customer")
            | "remove" -> (match Json.intOr "id" 0 j with id when id > 0 -> Ok(Drop id) | _ -> Error "a removal has the number of the customer")
            | other -> Error("a change that is no " + other)

    /// The customers of the seed with the changes made to them: the ones that were changed are what was saved, the removed ones are gone, the new ones follow in the order of their numbers.
    let apply (changes: Change list) (seed: Customer[]) : Customer[] =
        let removed = changes |> List.choose (fun c -> match c with Drop id -> Some id | Put _ -> None) |> Set.ofList
        let upserted = changes |> List.choose (fun c -> match c with Put x -> Some(x.Id, x) | Drop _ -> None) |> Map.ofList
        let kept = seed |> Array.filter (fun c -> not (removed.Contains c.Id)) |> Array.map (fun c -> match Map.tryFind c.Id upserted with Some x -> x | None -> c)
        let known = seed |> Array.map (fun c -> c.Id) |> Set.ofArray
        let added = upserted |> Map.toList |> List.filter (fun (id, _) -> not (known.Contains id) && not (removed.Contains id)) |> List.map snd
        Array.append kept (Array.ofList added)

    // ── the repository ──

    let private prefix : string = "customers/"

    /// Where the changed customers are kept: one record for each, in any `Store`: a table of a database (SurrealDB), a directory of files, the browser's storage.
    module Repository =

        let save (store: Store) (change: Change) (k: Result<unit, string> -> unit) : unit =
            store.Save (prefix + string (idOf change)) (encodeChange change) k

        /// Every change that was saved, in the order of the keys.  A record that cannot be read stops the loading with its key and its reason (the others are not guessed at).  The records
        /// are read one after the other, so a very long list is a deep chain of calls: this is for the changes of a workspace made by hand.
        let load (store: Store) (k: Result<Change list, string> -> unit) : unit =
            let rec go (keys: string list) (acc: Change list) : unit =
                match keys with
                | [] -> k (Ok(List.rev acc))
                | key :: rest ->
                    store.Load key (fun r ->
                        match r with
                        | Error e -> k (Error e)
                        | Ok None -> go rest acc
                        | Ok(Some text) ->
                            match decodeChange text with
                            | Ok c -> go rest (c :: acc)
                            | Error e -> k (Error(key + ": " + e)))
            store.Keys prefix (fun r -> match r with Ok keys -> go keys [] | Error e -> k (Error e))
