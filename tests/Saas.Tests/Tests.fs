module Saas.Tests.Tests

open FSharp.Math
open FSharp.Gui
open Wasmecto
open Saas

let money =
    testList "Money" [
        testCase "cents are written as dollars with a comma between the thousands and two decimals" <| fun () ->
            Expect.equal (Money.usd 123450L) "$1,234.50" "thousands"
            Expect.equal (Money.usd 0L) "$0.00" "zero"
            Expect.equal (Money.usd 5L) "$0.05" "a few cents"
            Expect.equal (Money.usd -300L) "-$3.00" "a negative"
        testCase "a card says a sum short, and never more than there is" <| fun () ->
            Expect.equal (Money.compact 84200L) "$842" "hundreds"
            Expect.equal (Money.compact 99999L) "$999" "$999.99 is not $1k"
            Expect.equal (Money.compact 100000L) "$1k" "a thousand"
            Expect.equal (Money.compact 1240000L) "$12.4k" "one decimal"
            Expect.equal (Money.compact 1200000L) "$12k" "a whole number of thousands has no decimal"
            Expect.equal (Money.compact 123456789L) "$1.2M" "millions"
            Expect.equal (Money.compact -150000L) "-$1.5k" "a negative"
        testCase "a change is written with its sign and one decimal" <| fun () ->
            Expect.equal (List.map Money.percentChange [ 42; -5; 0; 1000; -1234 ]) [ "+4.2%"; "-0.5%"; "0.0%"; "+100.0%"; "-123.4%" ] "signs"
    ]

let private asked = ref 0
let private counting : Auth.Provider = fun c -> asked.Value <- asked.Value + 1; Demo.provider c

let auth =
    testList "Auth" [
        testCase "an email has one at-sign, something before it, and a domain with a dot inside" <| fun () ->
            for ok in [ "a@b.co"; "mara@northwind.example"; "first.last+tag@sub.example.org" ] do Expect.isTrue (Auth.validEmail ok) ok
            for bad in [ ""; "a@b"; "@b.co"; "a@.co"; "a@b."; "a b@c.de"; "a@@b.co"; "a@b@c.de"; "plain" ] do Expect.isFalse (Auth.validEmail bad) ("not an email: " + bad)
        testCase "the email is told first, then the password, and good credentials pass" <| fun () ->
            Expect.equal (Auth.validate { Email = "nope"; Password = "x" }) (Some EmailInvalid) "email before password"
            Expect.equal (Auth.validate { Email = "a@b.co"; Password = "1234567" }) (Some PasswordTooShort) "seven characters"
            Expect.equal (Auth.validate { Email = "a@b.co"; Password = "12345678" }) None "eight"
        testCase "what a role may do" <| fun () ->
            let can r = [ ReadData; EditData; ManageMembers; ManageBilling ] |> List.map (Auth.can r)
            Expect.equal (can Owner) [ true; true; true; true ] "owner"
            Expect.equal (can Admin) [ true; true; true; false ] "admin pays nothing"
            Expect.equal (can Member) [ true; true; false; false ] "member"
            Expect.equal (can Viewer) [ true; false; false; false ] "viewer reads"
        testCase "every demo account signs in as itself, in its role, with the address written any way" <| fun () ->
            let roles = Demo.credentials |> List.map (fun c -> match Auth.signIn Demo.provider 0 { c with Email = "  " + c.Email.ToUpperInvariant() + " " } with Ok u -> u.Role | Error _ -> Viewer)
            Expect.equal roles [ Owner; Admin; Member; Viewer ] "the four roles"
            Expect.isTrue (Demo.credentials |> List.forall (fun c -> (Auth.validate c).IsNone)) "the demo's passwords are long enough for the page to ask for them"
        testCase "a wrong password and an unknown address are the same answer" <| fun () ->
            let wrongPassword = Auth.signIn Demo.provider 0 { Email = "mara@northwind.example"; Password = "not-the-one" }
            let unknown = Auth.signIn Demo.provider 0 { Email = "nobody@northwind.example"; Password = "owner-demo" }
            Expect.equal wrongPassword (Error WrongCredentials) "wrong password"
            Expect.equal unknown wrongPassword "it does not tell who has an account"
        testCase "credentials that are not well formed do not reach the provider" <| fun () ->
            asked.Value <- 0
            Auth.signIn counting 0 { Email = "mara"; Password = "owner-demo" } |> ignore
            Auth.signIn counting 0 { Email = "mara@northwind.example"; Password = "short" } |> ignore
            Expect.equal asked.Value 0 "neither was asked"
            Auth.signIn counting 0 { Email = "mara@northwind.example"; Password = "owner-demo" } |> ignore
            Expect.equal asked.Value 1 "a good pair is"
        testCase "after the fifth failure the page stops asking, even for the right password" <| fun () ->
            asked.Value <- 0
            let right = { Email = "mara@northwind.example"; Password = "owner-demo" }
            Expect.isTrue (Result.isOk (Auth.signIn counting (Auth.maxAttempts - 1) right)) "the last attempt is still one"
            Expect.equal (Auth.signIn counting Auth.maxAttempts right) (Error Locked) "then it is locked"
            Expect.equal asked.Value 1 "and the provider was not asked"
    ]

let plans =
    let pro = Plans.find Pro
    let team = Plans.find Team
    testList "Plans" [
        testCase "a plan costs its seats at the price of a seat; a year is twelve months less a fifth" <| fun () ->
            Expect.equal (Plans.price pro Monthly 4) 4800L "four seats of Pro"
            Expect.equal (Plans.price pro Yearly 4) 46080L "4800 * 12 * 0.8"
            Expect.equal (Plans.price team Yearly 3) 83520L "three seats of Team"
            Expect.equal (Plans.price (Plans.find Free) Yearly 50) 0L "Free is free"
            Expect.equal (Plans.perMonth pro Yearly 4) 3840L "the year, by the month"
            Expect.equal (Plans.saving pro 4) 11520L "what the year saves"
        testCase "a year is rounded to the cent, half up" <| fun () ->
            let odd = { pro with SeatCents = 1111L }
            Expect.equal (Plans.price odd Yearly 1) 10666L "1111 * 12 * 0.8 = 10665.6"
        testCase "the plans grow: limits and prices" <| fun () ->
            let ps = Plans.all
            Expect.isTrue (List.pairwise ps |> List.forall (fun (a, b) -> a.SeatCents < b.SeatCents && a.Limits.Seats < b.Limits.Seats && a.Limits.Projects < b.Limits.Projects && a.Limits.StorageGb < b.Limits.StorageGb)) "each plan is more than the one before"
        testCase "a plan says what it offers: its limits first, then its extras" <| fun () ->
            Expect.equal (Plans.features pro) [ "Up to 10 members"; "50 projects"; "100 GB storage"; "Email support"; "Export to CSV" ] "Pro"
            Expect.equal (Plans.features team |> List.item 2) "1 TB storage" "a thousand gigabytes is a terabyte"
        testCase "a move is blocked by what the workspace uses beyond the plan, and says what" <| fun () ->
            let used = { Seats = 4; Projects = 7; StorageGb = 12 }
            Expect.equal (Plans.blockers used (Plans.find Free)) [ TooManySeats(4, 3); TooManyProjects(7, 3); TooMuchStorage(12, 1) ] "to Free: all three limits"
            Expect.equal (Plans.blockers used pro) [] "Pro takes it"
            Expect.equal (Plans.change used Free Monthly) (Error [ TooManySeats(4, 3); TooManyProjects(7, 3); TooMuchStorage(12, 1) ]) "no move"
            Expect.equal (Plans.change used Team Yearly) (Ok { Plan = Team; Cadence = Yearly }) "a move up, and to a year"
            Expect.equal (Plans.change used Pro Yearly) (Ok { Plan = Pro; Cadence = Yearly }) "the same plan at another cadence"
            Expect.equal (Plans.blockerText (TooManySeats(4, 3))) "4 members, the plan has 3" "in words"
            Expect.equal (Plans.blockerText (TooMuchStorage(12, 1))) "12 GB used, the plan has 1" "storage"
    ]

let private customers = Customers.make 1800 11u
let private last = Customers.last

let customerTests =
    testList "Customers" [
        testCase "the same seed makes the same customers, another seed does not" <| fun () ->
            Expect.equal (Customers.make 50 3u) (Customers.make 50 3u) "the same"
            Expect.notEqual (Customers.make 50 3u) (Customers.make 50 4u) "another"
        testCase "no two customers have a name, and an address belongs to a name" <| fun () ->
            Expect.equal (customers |> Array.map (fun c -> c.Name) |> Array.distinct |> Array.length) customers.Length "names"
            Expect.isTrue (customers |> Array.forall (fun c -> Auth.validEmail c.Email && c.Email.StartsWith "billing@")) "addresses"
        testCase "what a customer is: a trial has not paid, one that left has a month it left in" <| fun () ->
            for c in customers do
                Expect.isTrue (c.Since >= 0 && c.Since <= last) "joined inside the data"
                Expect.isTrue (c.Seats >= 1 && c.Seats <= (Plans.find c.Plan).Limits.Seats) "seats inside the plan"
                match c.Status with
                | Churned -> Expect.isTrue (c.Left > c.Since && c.Left <= last) "it left after it joined"
                | Trial -> Expect.isTrue (c.Left = -1 && c.Plan <> Free && c.Since >= last - 1 && Customers.mrr c = 0L) "a trial of a paid plan, in the last two months, pays nothing"
                | Active -> Expect.equal c.Left -1 "still here"
            Expect.isTrue (customers |> Array.exists (fun c -> c.Status = Trial) && customers |> Array.exists (fun c -> c.Status = Churned)) "the demo has both"
        testCase "the series of the months is the sum of those that paid in each of them, and its last month is what the customers pay now" <| fun () ->
            let series = Customers.mrrSeries customers
            let naive (m: int) =
                customers |> Array.sumBy (fun c -> if c.Status <> Trial && c.Since <= m && (c.Left < 0 || m < c.Left) then (Plans.find c.Plan).SeatCents * int64 c.Seats else 0L)
            Expect.equal series.Length Customers.months "a value for every month"
            for m in [ 0; 1; 11; 12; 20; 34; 35 ] do Expect.equal series.[m] (naive m) ("month " + string m)
            Expect.equal series.[last] (customers |> Array.sumBy Customers.mrr) "the last month is the sum of what the active customers pay"
        testCase "the figures of the dashboard add up" <| fun () ->
            let k = Customers.kpis customers
            Expect.equal (k.Active + k.Trials + k.Churned) customers.Length "every customer is in one of the three"
            Expect.equal k.Mrr (Customers.mrrSeries customers).[last] "the revenue of the last month"
            Expect.isTrue (k.Mrr > 0L && k.MrrBefore > 0L) "there is revenue"
            Expect.isTrue (k.ChurnTenths >= 0 && k.ChurnTenths <= 1000) "a share of the customers"
        testCase "the months are written year-month, from 2024-01" <| fun () ->
            Expect.equal (List.map Customers.monthLabel [ 0; 8; 11; 12; 35 ]) [ "2024-01"; "2024-09"; "2024-12"; "2025-01"; "2026-12" ] "labels"
        testCase "a cell says what the customer is, and a customer that pays nothing has a dash" <| fun () ->
            let paying = customers |> Array.find (fun c -> c.Status = Active && c.Plan = Pro)
            let free = customers |> Array.find (fun c -> c.Plan = Free)
            Expect.equal (Customers.cell paying 0) "Pro" "plan"
            Expect.equal (Customers.cell paying 3) (Money.usd (Customers.mrr paying)) "money"
            Expect.equal (Customers.cell free 3) "–" "nothing"
            Expect.equal (Customers.cell paying 4) (Customers.monthLabel paying.Since) "since"
    ]

let rowTests =
    let names (rows: int[]) = rows |> Array.map (fun i -> customers.[i].Name)
    testList "The rows of the data view" [
        testCase "Export hands the file of the view to the host and says so in the status bar" <| fun () ->
            let files = ResizeArray<string * string>()
            let env = { Demo.env with Download = fun name text -> files.Add((name, text)) }
            let m = Model.init Demo.workspace |> fun m -> Model.update env m (Filter (Some Trial))
            let m = Model.update env m Export
            Expect.equal files.Count 1 "one file"
            Expect.equal (fst files.[0]) "customers.csv" "named"
            Expect.equal (snd files.[0]) (Customers.csv Demo.workspace.Customers m.Rows) "with the rows of the view"
            Expect.stringStarts m.Said "Exported" "and the status bar says so"
        testCase "the data view as a CSV file: the header, the rows of the view in its order, and what is read back is what the view shows" <| fun () ->
            let shown = Customers.rows customers "acme" (Some Active) (Some(3, false))
            let text = Customers.csv customers shown
            let back = (match FSharp.Wasm.Data.Csv.parse text with Ok r -> r | Error e -> failwith e)
            Expect.equal back.[0] [| "Name"; "Email"; "Plan"; "Status"; "Seats"; "MRR cents"; "Since"; "Country" |] "the header"
            Expect.equal (back.Length - 1) shown.Length "a record for each row of the view"
            Expect.isTrue (shown.Length > 1) "there is something to compare"
            Expect.equal back.[1].[0] customers.[shown.[0]].Name "the first row is the first of the view"
            Expect.equal back.[1].[5] (string (Customers.mrr customers.[shown.[0]])) "the amount in cents"
            Expect.isTrue (back |> Array.skip 1 |> Array.forall (fun r -> r.[3] = "Active")) "the filter is kept"
            Expect.equal (back |> Array.skip 1 |> Array.map (fun r -> int64 r.[5]) |> Array.pairwise |> Array.forall (fun (a, b) -> a >= b)) true "and the order: the amount down"
        testCase "no query, no status: every customer, by name" <| fun () ->
            let rows = Customers.rows customers "" None None
            Expect.equal rows.Length customers.Length "all"
            Expect.isTrue (rows |> Array.pairwise |> Array.forall (fun (a, b) -> System.String.Compare(customers.[a].Name, customers.[b].Name, System.StringComparison.OrdinalIgnoreCase) < 0)) "ascending"
        testCase "a query finds the name or the address, in any case, with blanks round it" <| fun () ->
            let rows = Customers.rows customers "  ACME " None None
            Expect.isTrue (rows.Length > 0 && rows.Length < customers.Length) "some"
            Expect.isTrue (rows |> Array.forall (fun i -> customers.[i].Name.ToLowerInvariant().Contains "acme" || customers.[i].Email.Contains "acme")) "all of them have it"
            Expect.equal (Customers.rows customers "no such customer" None None).Length 0 "none"
        testCase "a status keeps those of it" <| fun () ->
            let rows = Customers.rows customers "" (Some Trial) None
            Expect.isTrue (rows.Length > 0 && rows |> Array.forall (fun i -> customers.[i].Status = Trial)) "trials"
            Expect.equal rows.Length (Customers.kpis customers).Trials "as many as the dashboard says"
        testCase "a column sorts up and down, the money by its amount, and the rest by name" <| fun () ->
            let up = Customers.rows customers "" None (Some(3, true))
            let down = Customers.rows customers "" None (Some(3, false))
            let money i = Customers.mrr customers.[i]
            Expect.isTrue (up |> Array.pairwise |> Array.forall (fun (a, b) -> money a <= money b)) "up"
            Expect.isTrue (down |> Array.pairwise |> Array.forall (fun (a, b) -> money a >= money b)) "down"
            Expect.equal (money down.[0]) (customers |> Array.map Customers.mrr |> Array.max) "the most first"
            Expect.equal (names (Customers.rows customers "" None (Some(2, true)) |> Array.filter (fun i -> customers.[i].Seats = 1))) (names (Customers.rows customers "" None None |> Array.filter (fun i -> customers.[i].Seats = 1))) "where seats tie, by name"
        testCase "a month is sorted by its number" <| fun () ->
            let rows = Customers.rows customers "" None (Some(4, true))
            Expect.isTrue (rows |> Array.pairwise |> Array.forall (fun (a, b) -> customers.[a].Since <= customers.[b].Since)) "oldest first"
    ]

let private env = Demo.env
let private fresh () : Model = Model.init Demo.workspace
let private send (msgs: Msg list) (m: Model) : Model = msgs |> List.fold (Model.update env) m
let private owner : Credentials = { Email = "mara@northwind.example"; Password = "owner-demo" }
let private admin : Credentials = { Email = "jonas@northwind.example"; Password = "admin-demo" }
let private viewer : Credentials = { Email = "tom@northwind.example"; Password = "viewer-demo" }
let private signedIn (c: Credentials) : Model = fresh () |> send [ Fill c; SignIn ]
let private typed (f: Field) (text: string) : Msg list = [ for ch in text -> Typed(f, string ch) ]

let signIn =
    testList "Signing in" [
        testCase "a new model is signed out on the dashboard, shows every customer, and has bought what the workspace has" <| fun () ->
            let m = fresh ()
            Expect.isNone m.User "nobody"
            Expect.equal m.Page Dashboard "the first page"
            Expect.equal m.Rows.Length Demo.workspace.Customers.Length "every customer"
            Expect.equal m.Subscription Demo.workspace.Subscription "what was bought"
            Expect.equal m.Billing Monthly "priced as it is bought"
        testCase "what is typed goes into the field it was typed for, a key edits it, and a field has a limit" <| fun () ->
            let m = fresh () |> send (typed Email "mara@x.io" @ [ Pressed(Some Email, "Backspace"); Pressed(Some Email, "Backspace") ] @ typed Password "abc")
            Expect.equal m.Email "mara@x." "two characters back"
            Expect.equal m.Password "abc" "the other field"
            Expect.equal (fresh () |> send [ Typed(Email, String.replicate 300 "a") ]).Email.Length 254 "an address is at most 254 characters"
            Expect.equal (fresh () |> send [ Typed(Name, String.replicate 100 "n") ]).Preferences.Name.Length Model.nameLimit "a name is limited"
            Expect.equal (fresh () |> send [ Pressed(None, "a") ]).Email "" "a key with no field is nothing"
        testCase "a field is a line of text: the caret moves and the selection grows, a character goes in at the caret, Shift extends, Ctrl goes by word, Ctrl+A selects all" <| fun () ->
            let m = fresh () |> send (typed Email "mara@x.io")
            let at (m: Model) = (Model.buf m Email).Caret, (Model.buf m Email).Anchor
            Expect.equal (at m) (9, 9) "the caret is at the end of what was typed"
            let m1 = m |> send [ Pressed(Some Email, "Left"); Pressed(Some Email, "Left"); Typed(Email, "!") ]
            Expect.equal m1.Email "mara@x.!io" "typed at the caret, not at the end"
            Expect.equal (at m1) (8, 8) "the caret is after the new character"
            let m2 = { m1 with Shift = true } |> send [ Pressed(Some Email, "Left"); Pressed(Some Email, "Left") ]
            Expect.equal (at m2) (6, 8) "Shift extends the selection"
            Expect.equal ({ m2 with Shift = false } |> send [ Typed(Email, "Q") ]).Email "mara@xQio" "a character replaces the selection"
            Expect.equal (m |> send [ Pressed(Some Email, "Ctrl+A"); Pressed(Some Email, "Delete") ]).Email "" "Ctrl+A and Delete empty the field"
            Expect.equal (m |> send [ Pressed(Some Email, "Ctrl+Backspace") ]).Email "mara@x." "Ctrl+Backspace takes a word"
            Expect.equal (m |> send [ Caret(Email, 2, false); Typed(Email, "-") ]).Email "ma-ra@x.io" "a press in the field places the caret"
            let dragged = m |> send [ Caret(Email, 1, false); Caret(Email, 4, true) ]
            Expect.equal (at dragged) (4, 1) "a drag extends the selection from the press"
            Expect.equal (fresh () |> send (typed Email "ab" @ typed Search "cd" @ [ Pressed(Some Email, "Left"); Typed(Email, "x") ])).Email "axb" "each field keeps to its own caret: the one that is written into is where the caret is"
            Expect.equal (Model.buf (fresh () |> send (typed Email "ab" @ typed Search "cd")) Email).Caret 2 "another field that has not been written into since starts at its end (and not at the caret of the other)"
        testCase "the clipboard: a copy puts the selection on it, a cut takes it away, a paste is one line at the caret; a hidden password is never copied" <| fun () ->
            let copied = ResizeArray<string>()
            let pasteFor = ResizeArray<Field>()
            let env = { Demo.env with Copy = copied.Add; Paste = pasteFor.Add }
            let send (msgs: Msg list) (m: Model) = msgs |> List.fold (Model.update env) m
            let m = fresh () |> send (typed Email "mara@x.io" @ [ Pressed(Some Email, "Ctrl+A") ])
            m |> send [ Pressed(Some Email, "Ctrl+C") ] |> ignore
            Expect.equal (List.ofSeq copied) [ "mara@x.io" ] "the selection went to the host"
            let cut = m |> send [ Pressed(Some Email, "Ctrl+X") ]
            Expect.equal (cut.Email, List.ofSeq copied) ("", [ "mara@x.io"; "mara@x.io" ]) "a cut copies and empties"
            m |> send [ Pressed(Some Email, "Ctrl+V") ] |> ignore
            Expect.equal (List.ofSeq pasteFor) [ Email ] "a paste asks the host, for the field that asked"
            let pasted = cut |> send [ Pasted(Email, "a\r\nb") ]
            Expect.equal pasted.Email "a b" "what comes back is one line, at the caret"
            copied.Clear()
            let pw = fresh () |> send (typed Password "secret" @ [ Pressed(Some Password, "Ctrl+A"); Pressed(Some Password, "Ctrl+C"); Pressed(Some Password, "Ctrl+X") ])
            Expect.equal copied.Count 0 "nothing from a hidden password"
            Expect.equal pw.Password "secret" "and it is not cut either"
            let shown = fresh () |> send (typed Password "secret" @ [ Reveal true; Pressed(Some Password, "Ctrl+A"); Pressed(Some Password, "Ctrl+C") ])
            Expect.equal (List.ofSeq copied) [ "secret" ] "a password that is shown may be copied"
        testCase "the demo's buttons fill the form, and typing again takes the old error away" <| fun () ->
            let m = fresh () |> send [ Fill { owner with Password = "wrong-one" }; SignIn ]
            Expect.isSome m.Error "refused"
            Expect.isNone (m |> send [ Typed(Email, "x") ]).Error "an edit starts again"
            Expect.equal (fresh () |> send [ Fill owner ]).Email owner.Email "filled"
        testCase "a refusal counts, empties the password and says why; a password that is too short is not an attempt" <| fun () ->
            let wrong = fresh () |> send [ Fill { owner with Password = "not-the-one" }; SignIn ]
            Expect.equal wrong.Error (Some WrongCredentials) "wrong"
            Expect.equal (wrong.Failures, wrong.Password) (1, "") "one failure, the password is gone"
            Expect.isNone wrong.User "not in"
            let short = fresh () |> send [ Fill { owner with Password = "short" }; SignIn ]
            Expect.equal (short.Error, short.Failures) (Some PasswordTooShort, 0) "told, and not counted"
            Expect.equal (fresh () |> send [ Fill { owner with Email = "mara" }; SignIn ]).Error (Some EmailInvalid) "the address first"
        testCase "after the fifth refusal the page is locked, for the right password too, and the lock is not counted again" <| fun () ->
            let attempt = [ Fill { owner with Password = "not-the-one" }; SignIn ]
            let five = fresh () |> send (List.concat (List.replicate Auth.maxAttempts attempt))
            Expect.equal five.Failures Auth.maxAttempts "five"
            let locked = five |> send [ Fill owner; SignIn ]
            Expect.equal locked.Error (Some Locked) "locked"
            Expect.isNone locked.User "the right password does not help"
            Expect.equal locked.Failures Auth.maxAttempts "the lock is not an attempt"
        testCase "good credentials sign in: the password is not kept, the failures are cleared, the name is the person's" <| fun () ->
            let m = fresh () |> send ([ Fill { owner with Password = "not-the-one" }; SignIn; Fill owner; SignIn ])
            Expect.equal (m.User |> Option.map (fun u -> u.Role)) (Some Owner) "the owner"
            Expect.equal (m.Password, m.Failures, m.Error) ("", 0, None) "clean"
            Expect.equal m.Preferences.Name "Mara Lindqvist" "the profile starts with the name"
            Expect.equal (m.Page, m.Said) (Dashboard, "Signed in.") "on the dashboard"
        testCase "Enter in the password signs in, and in the address it does nothing" <| fun () ->
            let ready = fresh () |> send [ Fill owner ]
            Expect.isNone (ready |> send [ Pressed(Some Email, "Enter") ]).User "not from the address"
            Expect.isSome (ready |> send [ Pressed(Some Password, "Enter") ]).User "from the password"
        testCase "signing out keeps what was bought and what was chosen, and drops what was typed and where the person was" <| fun () ->
            let m = signedIn owner |> send [ Dark false; Go PlansPage; Billed Yearly; Choose Team; Scrolled 120.0f; Fit(Vec2.create 1000.0f 700.0f); SignOut ]
            Expect.isNone m.User "out"
            Expect.equal m.Subscription { Plan = Team; Cadence = Yearly } "the subscription stays"
            Expect.isFalse m.Preferences.Dark "the theme stays"
            Expect.equal (m.Email, m.Password, m.Page, m.Scroll, m.Preferences.Name) ("", "", Dashboard, 0.0f, "") "what was typed and where, gone"
            Expect.equal (m.Window.X, m.Window.Y) (1000.0f, 700.0f) "the window is the same window"
            Expect.equal m.Said "Signed out." "and says so"
            Expect.equal m.Workspace.Subscription m.Subscription "the next sign-in sees it"
        testCase "the focus goes to the password after a refusal, to the address after a sign-out, and nowhere on a repeat" <| fun () ->
            let refused = fresh () |> send [ Fill { owner with Password = "not-the-one" } ]
            let after = Model.update env refused SignIn
            Expect.equal (Model.focusRequest refused after) (Some(Field.id Password)) "the password"
            Expect.equal (Model.focusRequest after (Model.update env { after with Password = "not-the-one" } SignIn)) None "the same error again: no new request"
            let inside = signedIn owner
            Expect.equal (Model.focusRequest inside (Model.update env inside SignOut)) (Some(Field.id Email)) "the address"
            Expect.equal (Model.focusRequest (fresh () |> send [ Fill owner ]) inside) None "a good sign-in"
        testCase "a field is found by its id, and only by its own" <| fun () ->
            for f in [ Email; Password; Search; Name ] do Expect.equal (Field.ofId (Field.id f)) (Some f) (Field.id f)
            Expect.equal (Field.ofId "shell/nav/plans") None "not a field"
    ]

let workspaceModel =
    testList "The workspace" [
        testCase "a page change closes the drawer, scrolls to the top and forgets a refusal and a price that was only looked at" <| fun () ->
            let m = signedIn owner |> send [ Go PlansPage; Drawer true; Scrolled 300.0f; Billed Yearly; Hovered("mrr", Some(Vec2.create 1.0f 2.0f)); Go SettingsPage ]
            Expect.equal (m.Page, m.Drawer, m.Scroll) (SettingsPage, false, 0.0f) "a clean page"
            Expect.equal m.Billing Monthly "back to what is bought"
            Expect.isNone m.Hover "no chart under the pointer"
        testCase "a window of the same size is not a change, another is" <| fun () ->
            let m = fresh () |> send [ Fit(Vec2.create 800.0f 600.0f) ]
            Expect.equal (m.Window.X, m.Window.Y) (800.0f, 600.0f) "told"
            Expect.isTrue (obj.ReferenceEquals(Model.update env m (Fit(Vec2.create 800.0f 600.0f)), m)) "the very same model"
        testCase "the status keeps those of it, and the data view starts again from the top" <| fun () ->
            let m = signedIn owner |> send [ GridState { Grid.start with Selected = Some(3, 1) }; Filter(Some Trial) ]
            Expect.equal m.Rows.Length (Customers.kpis Demo.workspace.Customers).Trials "as many as the dashboard says"
            Expect.equal m.Grid Grid.start "no selection left behind"
            Expect.equal (m |> send [ Filter None ]).Rows.Length Demo.workspace.Customers.Length "all again"
        testCase "a column sorts up, then down, then not at all; another column starts up" <| fun () ->
            let sorted = fun msgs -> (signedIn owner |> send msgs).Sort
            Expect.equal (sorted [ SortBy 3 ]) (Some(3, true)) "up"
            Expect.equal (sorted [ SortBy 3; SortBy 3 ]) (Some(3, false)) "down"
            Expect.equal (sorted [ SortBy 3; SortBy 3; SortBy 3 ]) None "by name again"
            Expect.equal (sorted [ SortBy 3; SortBy 3; SortBy 2 ]) (Some(2, true)) "another column"
            let m = signedIn owner |> send [ SortBy 3; SortBy 3 ]
            Expect.equal (Customers.mrr Demo.workspace.Customers.[m.Rows.[0]]) (Demo.workspace.Customers |> Array.map Customers.mrr |> Array.max) "the most first"
        testCase "the search finds as it is typed, Escape clears it, and it has a limit" <| fun () ->
            let m = signedIn owner |> send (typed Search "ACME")
            Expect.isTrue (m.Rows.Length > 0 && m.Rows.Length < Demo.workspace.Customers.Length) "some"
            Expect.equal (m |> send [ Pressed(Some Search, "Escape") ]).Rows.Length Demo.workspace.Customers.Length "all again"
            Expect.equal (signedIn owner |> send [ Typed(Search, String.replicate 200 "x") ]).Search.Length Model.searchLimit "limited"
        testCase "the customer under the selected cell is the one of the row, in the order that is shown" <| fun () ->
            let m = signedIn owner |> send [ Typed(Search, "acme") ]
            Expect.isNone (Model.selected m) "nothing selected"
            let picked = m |> send [ GridState { Grid.start with Selected = Some(1, 2) } ]
            Expect.equal (Model.selected picked) (Some Demo.workspace.Customers.[m.Rows.[1]]) "the second row of the shown ones"
            Expect.isNone (Model.selected { picked with Grid = { Grid.start with Selected = Some(m.Rows.Length, 0) } }) "a row beyond the end is none"
        testCase "only the owner changes the plan; a move the workspace does not fit is refused with what stands in its way" <| fun () ->
            let bought = signedIn owner |> send [ Choose Team ]
            Expect.equal bought.Subscription { Plan = Team; Cadence = Monthly } "bought"
            Expect.equal bought.Said "Subscribed to Team, billed monthly." "said"
            for c in [ admin; viewer ] do
                let m = signedIn c |> send [ Choose Team ]
                Expect.equal m.Subscription Demo.workspace.Subscription ("not " + c.Email)
            let refused = signedIn owner |> send [ Choose Free ]
            Expect.equal refused.Subscription Demo.workspace.Subscription "unchanged"
            Expect.equal refused.Refused (Some(Free, [ TooManySeats(4, 3); TooManyProjects(7, 3); TooMuchStorage(12, 1) ])) "and why"
            Expect.isNone (refused |> send [ Billed Yearly ]).Refused "another price takes the refusal away"
        testCase "the page prices a cadence without buying it; choosing the plan one has buys the cadence" <| fun () ->
            let looked = signedIn owner |> send [ Go PlansPage; Billed Yearly ]
            Expect.equal (looked.Billing, looked.Subscription.Cadence) (Yearly, Monthly) "priced, not bought"
            let bought = looked |> send [ Choose Pro ]
            Expect.equal bought.Subscription { Plan = Pro; Cadence = Yearly } "the same plan, another cadence"
            Expect.equal bought.Said "Subscribed to Pro, billed yearly." "said"
        testCase "the chart that the pointer leaves is the only one that lets go" <| fun () ->
            let at = Vec2.create 10.0f 20.0f
            let m = signedIn owner |> send [ Hovered("mrr", Some at) ]
            Expect.equal (m.Hover |> Option.map fst) (Some "mrr") "over the first"
            Expect.equal (m |> send [ Hovered("status", None) ]).Hover m.Hover "another chart's leave changes nothing"
            Expect.isNone (m |> send [ Hovered("mrr", None) ]).Hover "its own does"
        testCase "the settings are what the person set" <| fun () ->
            let m = signedIn owner |> send [ Dark false; ProductEmails false; WeeklyDigest true ]
            Expect.equal (m.Preferences.Dark, m.Preferences.ProductEmails, m.Preferences.WeeklyDigest) (false, false, true) "all three"
        testCase "what a role may do is what the model says" <| fun () ->
            Expect.isFalse (Model.can (fresh ()) ReadData) "nobody may nothing"
            Expect.equal ([ owner; admin; viewer ] |> List.map (fun c -> Model.can (signedIn c) ManageBilling)) [ true; false; false ] "billing is the owner's"
    ]

// ── the scene ────────────────────────────────────────────────────────────────

open FSharp.Graphics.Core
open FSharp.Graphics.Scene

let private wide = Vec2.create 1280.0f 800.0f
let private phone = Vec2.create 390.0f 800.0f

let private newApp () = App.start TextEngine.approximate env (fun () -> 0.0)

/// The semantic nodes of a frame: the app builds for the window, so that what the host would do is done.
let private nodesOf (app: Host<Model, Msg>) (window: Vec2) : Semantics[] = SemanticTree.walk (app.Build(0.0f, window))

let private has (role: Role) (name: string) (nodes: Semantics[]) : bool = nodes |> Array.exists (fun s -> s.Role = role && s.Name = name)

/// The scene as the host sees it: laid out for the window.  Pointer and keys are routed against it, as `CanvasHost` does.
let private resolved (app: Host<Model, Msg>) (window: Vec2) : Scene = Resolve.resolve TextEngine.approximate window.X (app.Build(0.0f, window))

let private centreOf (app: Host<Model, Msg>) (window: Vec2) (id: string) : Vec2 =
    let node = SemanticTree.collect (resolved app window) |> Array.find (fun n -> n.Info.Id = id)
    Vec2.create (node.Bounds.X + node.Bounds.W * 0.5f) (node.Bounds.Y + node.Bounds.H * 0.5f)

/// A press and a release at the middle of an element, through the same dispatcher a host has.
let private click (app: Host<Model, Msg>) (window: Vec2) (id: string) : unit =
    let at = centreOf app window id
    let d = Hit.Dispatcher()
    d.Handle(resolved app window, PointerMove at) |> ignore
    d.Handle(resolved app window, PointerDown(at, 0)) |> ignore
    d.Handle(resolved app window, PointerUp(at, 0)) |> ignore

/// What a person does at the keyboard: a key that is not text, or a character of text.
let private key (app: Host<Model, Msg>) (window: Vec2) (k: string) : unit = Hit.Dispatcher().Handle(resolved app window, KeyDown k) |> ignore
let private text (app: Host<Model, Msg>) (window: Vec2) (t: string) : unit = Hit.Dispatcher().Handle(resolved app window, TextInput t) |> ignore

let private enter (app: Host<Model, Msg>) (window: Vec2) (c: Credentials) : unit =
    app.Dispatch(Fill c)
    click app window "signin/submit"

let scene =
    testList "The scene" [
        testCase "the sign-in page has a card with the two fields, the demo's four accounts and a button, and no workspace" <| fun () ->
            let nodes = nodesOf (newApp ()) wide
            Expect.equal (nodes |> Array.filter (fun s -> s.Role = Role.TextBox) |> Array.map (fun s -> s.Id)) [| Field.id Email; Field.id Password |] "two fields, in the order of the form"
            Expect.isTrue (nodes |> has Role.Button "Sign in") "the button"
            Expect.equal (nodes |> Array.filter (fun s -> s.Role = Role.Button && s.Id.StartsWith "signin/demo/") |> Array.map (fun s -> s.Name)) [| "Owner"; "Admin"; "Member"; "Viewer" |] "one for each role"
            Expect.isFalse (nodes |> Array.exists (fun s -> s.Role = Role.Tab)) "no navigation before the sign-in"
        testCase "a person signs in with the buttons and the keyboard: the demo fills the form, typing goes to the focused field, the shell appears" <| fun () ->
            let app = newApp ()
            click app wide "signin/demo/Owner"
            Expect.equal app.Model.Email owner.Email "the form is filled"
            Expect.equal app.Model.Password owner.Password "with the password"
            click app wide "signin/submit"
            let nodes = nodesOf app wide
            Expect.equal (app.Model.User |> Option.map (fun u -> u.Role)) (Some Owner) "the owner is in"
            Expect.equal (nodes |> Array.filter (fun s -> s.Role = Role.Tab && s.Id.StartsWith "shell/nav/") |> Array.map (fun s -> s.Id)) [| "shell/nav/dashboard"; "shell/nav/customers"; "shell/nav/plans"; "shell/nav/settings"; "shell/nav/signout" |] "the five sections"
            Expect.isTrue (nodes |> Array.exists (fun s -> s.Role = Role.Tab && s.Id = "shell/nav/dashboard" && s.Selected)) "the dashboard is the first"
            Expect.isFalse (nodes |> Array.exists (fun s -> s.Role = Role.TextBox)) "no field on the dashboard"
        testCase "the password is drawn as stars and shown when asked" <| fun () ->
            let app = newApp ()
            click app wide (Field.id Password)
            text app wide "secret99"
            Expect.equal app.Model.Password "secret99" "typed into the focused field"
            let field () = nodesOf app wide |> Array.find (fun s -> s.Id = Field.id Password)
            Expect.equal (field ()).Value "********" "stars"
            click app wide "signin/reveal"
            Expect.equal (field ()).Value "secret99" "the text"
        testCase "Enter in the password field signs in, a wrong password says so in the card, and the focus is on the password" <| fun () ->
            let app = newApp ()
            click app wide (Field.id Email)
            text app wide admin.Email
            click app wide (Field.id Password)
            text app wide "wrong-one"
            key app wide "Enter"
            Expect.equal app.Model.Error (Some WrongCredentials) "refused"
            let said = nodesOf app wide |> Array.tryFind (fun s -> s.Id = "signin/message")
            Expect.equal (said |> Option.map (fun s -> s.Name, s.Live)) (Some(Auth.message WrongCredentials, Live.Assertive)) "the card says why, and a screen reader hears it at once"
            Expect.equal app.State.Focus (Some(Field.id Password)) "the password has the focus again"
            text app wide admin.Password
            key app wide "Enter"
            Expect.equal (app.Model.User |> Option.map (fun u -> u.Role)) (Some Admin) "in"
        testCase "after a sign-out the sign-in page says so, politely, and a refusal says its own thing instead" <| fun () ->
            let app = newApp ()
            let said () = nodesOf app wide |> Array.tryFind (fun s -> s.Id = "signin/message") |> Option.map (fun s -> s.Name, s.Live)
            Expect.isNone (said ()) "a page that has not been signed out of says nothing"
            enter app wide owner
            click app wide "shell/nav/signout"
            Expect.equal (said ()) (Some("Signed out.", Live.Polite)) "heard, not interrupting"
            click app wide (Field.id Email)
            text app wide owner.Email
            click app wide (Field.id Password)
            text app wide "wrong-one"
            key app wide "Enter"
            Expect.equal (said ()) (Some(Auth.message WrongCredentials, Live.Assertive)) "the refusal is louder, and the only thing said"
        testCase "what the workspace says in its status line is announced politely, on a phone too" <| fun () ->
            let app = newApp ()
            let announced (window: Vec2) = nodesOf app window |> Array.filter (fun s -> s.Live <> Live.Off) |> Array.map (fun s -> s.Name, s.Live)
            enter app wide owner
            Expect.equal (announced wide) [| "Signed in.", Live.Polite |] "heard once the workspace is there"
            let phone = Vec2.create 390.0f 780.0f
            Expect.equal (announced phone) [| "Signed in.", Live.Polite |] "the phone has no status bar and the same live region"
        testCase "the sections of the shell lead to their pages, and sign out leads back" <| fun () ->
            let app = newApp ()
            enter app wide owner
            for (id, page) in [ "shell/nav/customers", CustomersPage; "shell/nav/plans", PlansPage; "shell/nav/settings", SettingsPage; "shell/nav/dashboard", Dashboard ] do
                click app wide id
                Expect.equal app.Model.Page page id
            click app wide "shell/nav/signout"
            Expect.isNone app.Model.User "signed out"
            Expect.isTrue (nodesOf app wide |> has Role.Button "Sign in") "the sign-in page"
        testCase "the dashboard has four cards and two charts that the pointer can be over" <| fun () ->
            let app = newApp ()
            enter app wide owner
            let nodes = nodesOf app wide
            Expect.isTrue (nodes |> has (Role.Heading 1) "Cumulus") "the product"
            let images = nodes |> Array.filter (fun s -> s.Role = Role.Image)
            Expect.equal (images |> Array.filter (fun s -> s.Id.StartsWith "dashboard/") |> Array.length) 4 "the four cards"
            Expect.equal (images |> Array.filter (fun s -> not (s.Id.StartsWith "dashboard/")) |> Array.length) 2 "and the two charts"
            Expect.isTrue (images |> Array.exists (fun s -> s.Name.StartsWith "Monthly recurring revenue: $")) "the first card says the revenue"
        testCase "the data view shows the customers, sorts by a column and finds by the search" <| fun () ->
            let app = newApp ()
            enter app wide owner
            click app wide "shell/nav/customers"
            Expect.equal (nodesOf app wide |> Array.filter (fun s -> s.Role = Role.Grid) |> Array.map (fun s -> s.Name)) [| "Customers" |] "one grid"
            click app wide (Field.id Search)
            text app wide "acme"
            Expect.isTrue (app.Model.Rows.Length < Demo.workspace.Customers.Length) "the rows were searched"
            click app wide "customers/status/Trial"
            Expect.equal app.Model.StatusFilter (Some Trial) "the chip"
            Expect.isTrue (app.Model.Rows |> Array.forall (fun i -> Demo.workspace.Customers.[i].Status = Trial)) "only trials"
        testCase "the plans: the owner can choose, the others are told that only the owner can" <| fun () ->
            let ownerApp = newApp ()
            enter ownerApp wide owner
            click ownerApp wide "shell/nav/plans"
            let button (app: Host<Model, Msg>) (name: string) = nodesOf app wide |> Array.find (fun s -> s.Id = "plans/" + name)
            Expect.isFalse (button ownerApp "Team").Disabled "the owner may"
            Expect.isTrue (button ownerApp "Pro").Disabled "the plan they have is not a button to press"
            click ownerApp wide "plans/Team"
            Expect.equal ownerApp.Model.Subscription.Plan Team "bought"
            let viewerApp = newApp ()
            enter viewerApp wide viewer
            click viewerApp wide "shell/nav/plans"
            Expect.isTrue (button viewerApp "Team").Disabled "a viewer may not"
            Expect.isTrue (nodesOf viewerApp wide |> Array.exists (fun s -> s.Name.Contains "Only the owner")) "and is told"
        testCase "the settings have a name field and three switches, and the dark theme switches the theme" <| fun () ->
            let app = newApp ()
            enter app wide owner
            click app wide "shell/nav/settings"
            let nodes = nodesOf app wide
            Expect.equal (nodes |> Array.filter (fun s -> s.Role = Role.TextBox) |> Array.map (fun s -> s.Id)) [| Field.id Name |] "the name"
            Expect.equal (nodes |> Array.filter (fun s -> s.Role = Role.Switch) |> Array.map (fun s -> s.Id)) [| "settings/dark"; "settings/emails"; "settings/digest" |] "three switches"
            Expect.isTrue app.Model.Preferences.Dark "dark at first"
            click app wide "settings/dark"
            Expect.isFalse app.Model.Preferences.Dark "light"
            Expect.equal (App.theme wide app.Model).Background Theme.light.Background "and the page is drawn in the light theme"
        testCase "the card of the sign-in does not move when the error shows" <| fun () ->
            let app = newApp ()
            let top () = (SemanticTree.collect (resolved app wide) |> Array.find (fun n -> n.Info.Id = "signin/submit")).Bounds.Y
            let before = top ()
            app.Dispatch(Fill { owner with Password = "not-the-one" })
            click app wide "signin/submit"
            Expect.isSome (app.Model.Error) "the error shows"
            Expect.equal (top ()) before "the button stays where it was"
        testCase "the buttons of the plans stand on one line, whatever the plans offer" <| fun () ->
            let app = newApp ()
            enter app wide owner
            click app wide "shell/nav/plans"
            let ys = [ "Free"; "Pro"; "Team" ] |> List.map (fun p -> (SemanticTree.collect (resolved app wide) |> Array.find (fun n -> n.Info.Id = "plans/" + p)).Bounds.Y)
            Expect.equal (List.distinct ys).Length 1 (sprintf "one line: %A" ys)
        testCase "on a phone the cards of the dashboard are one under the other, each as wide as the page, and the addresses stay in their card" <| fun () ->
            let app = newApp ()
            enter app phone owner
            let cards = SemanticTree.collect (resolved app phone) |> Array.filter (fun n -> n.Info.Role = Role.Image && n.Info.Id.StartsWith "dashboard/")
            Expect.equal cards.Length 4 "four"
            Expect.isTrue (cards |> Array.forall (fun n -> n.Bounds.W >= phone.X - 40.0f && n.Bounds.X = cards.[0].Bounds.X)) "one column, as wide as the page"
            app.Dispatch(Go SettingsPage)
            let emails = SemanticTree.collect (resolved app phone) |> Array.filter (fun n -> n.Info.Role = Role.StaticText && n.Info.Name.EndsWith "@northwind.example" && n.Visible)
            Expect.equal emails.Length 4 "the four members"
            Expect.isTrue (emails |> Array.forall (fun n -> n.Bounds.X + n.Bounds.W <= phone.X - 32.0f + 1.0f)) "inside the card"
        testCase "on a phone the navigation is a drawer, the touch theme is used, and no button reaches past the window" <| fun () ->
            let app = newApp ()
            Expect.equal (App.theme phone app.Model).Target (Theme.touch Theme.dark).Target "touch targets below the compact width"
            enter app phone owner
            let placed () = SemanticTree.collect (resolved app phone)
            for page in [ Dashboard; CustomersPage; PlansPage; SettingsPage ] do
                app.Dispatch(Go page)
                let nodes = nodesOf app phone
                Expect.isTrue (nodes |> Array.exists (fun s -> s.Id = "shell/menu")) (string page + " has the button of the drawer")
                Expect.isFalse (nodes |> Array.exists (fun s -> s.Role = Role.Tab && s.Id.StartsWith "shell/nav/")) (string page + ": the navigation is in the drawer, which is shut")
                Expect.isTrue (placed () |> Array.forall (fun n -> n.Info.Role <> Role.Button || not n.Visible || n.Bounds.X + n.Bounds.W <= phone.X + 1.0f)) (string page + ": no button is wider than the window")
            click app phone "shell/menu"
            Expect.isTrue app.Model.Drawer "the menu opens the drawer"
            Expect.equal (nodesOf app phone |> Array.filter (fun s -> s.Role = Role.Tab && s.Id.StartsWith "shell/nav/") |> Array.length) 5 "and the five sections are in it"
    ]

// ── what is kept ─────────────────────────────────────────────────

let private answer (run: (Result<'a, string> -> unit) -> unit) : Result<'a, string> =
    let box : Result<'a, string> option ref = ref None
    run (fun r -> box.Value <- Some r)
    match box.Value with Some r -> r | None -> Error "no answer"

let private select (row: int) : Msg = GridState { Grid.start with Selected = Some(row, 0) }
let private cmp (m: Model) : Customer[] = m.Workspace.Customers

let persistence =
    testList "What is kept" [
        testCase "the settings are written and read back, and a text that is not one is refused with a reason" <| fun () ->
            let s = { Dark = false; ProductEmails = false; WeeklyDigest = true; Subscription = { Plan = Team; Cadence = Yearly } }
            Expect.equal (Persist.decodeSettings (Persist.encodeSettings s)) (Ok s) "round trip"
            let why r = (match r with Error e -> e | Ok _ -> "")
            Expect.stringContains (why (Persist.decodeSettings "nonsense")) "not JSON" "garbage"
            Expect.stringContains (why (Persist.decodeSettings (Persist.encodeChange (Drop 3)))) "not a saas.settings" "another kind"
            Expect.stringContains (why (Persist.decodeSettings (FSharp.Wasm.Store.Envelope.wrap "saas.settings" 1 (FSharp.Wasm.Data.JObj [ "plan", FSharp.Wasm.Data.JStr "gold"; "cadence", FSharp.Wasm.Data.JStr "yearly" ])))) "not one that this product knows" "a plan that does not exist"
        testCase "a customer is written and read back with every field, texts of any kind included; a record that is broken is told why" <| fun () ->
            let c = { Id = 1801; Name = "Ünïcode \"Quote\" 日本語 😀"; Email = "a@b.co"; Country = "–"; Plan = Team; Seats = 12; Status = Churned; Since = 5; Left = 9 }
            Expect.equal (Persist.decodeChange (Persist.encodeChange (Put c))) (Ok(Put c)) "an upsert"
            Expect.equal (Persist.decodeChange (Persist.encodeChange (Drop 7))) (Ok(Drop 7)) "a removal"
            let broken (j: FSharp.Wasm.Data.Json) = Persist.decodeChange (FSharp.Wasm.Store.Envelope.wrap "saas.customer" 1 j)
            let why r = (match r with Error e -> e | Ok _ -> "")
            let json (text: string) = FSharp.Wasm.Data.Json.parse text |> Result.defaultValue FSharp.Wasm.Data.JNull
            Expect.stringContains (why (broken (json "{\"op\":\"burn\"}"))) "no burn" "an op"
            Expect.stringContains (why (broken (json "{\"op\":\"upsert\",\"customer\":{\"id\":1,\"plan\":\"pro\",\"status\":\"active\",\"seats\":1,\"since\":99}}"))) "outside the data" "a month that is not there"
            Expect.stringContains (why (broken (json "{\"op\":\"upsert\",\"customer\":{\"id\":1,\"plan\":\"pro\",\"status\":\"active\",\"seats\":0,\"since\":1}}"))) "at least one seat" "seats"
            Expect.stringContains (why (broken (json "{\"op\":\"remove\"}"))) "number of the customer" "a removal without a number"
        testCase "changes laid over the seed: changed ones replace, removed ones are gone, new ones follow in the order of their numbers" <| fun () ->
            let seed = Customers.make 5 3u
            let changed = { seed.[1] with Status = Churned; Left = Customers.last }
            let added2, added1 = { seed.[0] with Id = 8; Name = "Eight" }, { seed.[0] with Id = 6; Name = "Six" }
            let result = Persist.apply [ Put added2; Put changed; Drop 3; Put added1; Drop 9 ] seed
            Expect.equal (result |> Array.map (fun c -> c.Id)) [| 1; 2; 4; 5; 6; 8 |] "3 is gone, 6 and 8 follow"
            Expect.equal result.[1] changed "the changed one is the saved one"
            Expect.equal (Persist.apply [] seed) seed "nothing changed, the seed"
            Expect.equal (Persist.apply [ Put seed.[2]; Drop 2 ] seed |> Array.map (fun c -> c.Id)) [| 1; 3; 4; 5 |] "a removal wins over nothing that was there"
        testCase "the repository keeps one record for each customer in any store, and loads them in the order of the keys; a record that cannot be read stops the load with its key" <| fun () ->
            let store = FSharp.Wasm.Store.Store.memory ()
            let c n = { Id = n; Name = "C" + string n; Email = "c" + string n + "@x.co"; Country = "–"; Plan = Pro; Seats = 1; Status = Trial; Since = 35; Left = -1 }
            for change in [ Put(c 1801); Drop 4; Put(c 1802); Put(c 1801 |> fun x -> { x with Name = "Renamed" }) ] do
                Expect.equal (answer (Persist.Repository.save store change)) (Ok()) "saved"
            Expect.equal (answer (store.Keys "") |> Result.map List.length) (Ok 3) "one record for each customer: the later save of 1801 replaced the first"
            Expect.equal (answer (Persist.Repository.load store)) (Ok [ Put { c 1801 with Name = "Renamed" }; Put(c 1802); Drop 4 ]) "loaded in the order of the keys, which is the order of their text"
            answer (store.Save "customers/zz" "garbage") |> ignore
            Expect.isTrue (match answer (Persist.Repository.load store) with Error e -> e.StartsWith "customers/zz: " | Ok _ -> false) "the key says which one"
            Expect.equal (answer (Persist.Repository.load (FSharp.Wasm.Store.Store.unavailable "no storage"))) (Error "no storage") "a store that is not there is an error, not an empty workspace"
        testCase "a customer is made from a name and an email: a trial of Pro, selected, and in the outbox; what is missing is said and nothing is made" <| fun () ->
            let m0 = signedIn owner
            let n0 = (cmp m0).Length
            let refused = m0 |> send (typed NewName "Acme") |> send [ AddCustomer ]
            Expect.equal (cmp refused).Length n0 "no email, no customer"
            Expect.equal refused.Said "The customer needs an email address." "said"
            let none = m0 |> send (typed NewEmail "a@b.co") |> send [ AddCustomer ]
            Expect.equal none.Said "The customer needs a name." "no name"
            let m = m0 |> send (typed NewName "  Acme Rockets  " @ typed NewEmail "ops@acme.example" @ [ AddCustomer ])
            Expect.equal (cmp m).Length (n0 + 1) "one more"
            let c = (cmp m).[n0]
            Expect.equal (c.Id, c.Name, c.Email, c.Plan, c.Status, c.Since, c.Left) (1801, "Acme Rockets", "ops@acme.example", Pro, Trial, Customers.last, -1) "a trial of Pro, from this month, the name trimmed"
            Expect.equal (Model.selected m) (Some c) "and it is the selected row"
            Expect.equal (m.NewName, m.NewEmail) ("", "") "the fields are empty again"
            Expect.equal m.Outbox [ Put c ] "and it waits to be kept"
            Expect.equal (m.Search, m.StatusFilter) ("", None) "a filter that would hide it is gone"
        testCase "the status of the selected customer is changed, and a churned one has left this month; the row stays selected" <| fun () ->
            let m0 = signedIn owner |> send [ select 0 ]
            let c0 = (Model.selected m0).Value
            let target = if c0.Status = Churned then Active else Churned
            let m = m0 |> send [ SetStatus target ]
            let c = (cmp m) |> Array.find (fun x -> x.Id = c0.Id)
            Expect.equal c.Status target "changed"
            Expect.equal c.Left (if target = Churned then Customers.last else -1) "left this month, or not at all"
            Expect.equal (Model.selected m |> Option.map (fun x -> x.Id)) (Some c0.Id) "still the same customer on show"
            Expect.equal m.Outbox [ Put c ] "kept"
            Expect.equal (m |> send [ SetStatus target ]).Outbox m.Outbox "the same status again is no change: nothing is kept twice"
        testCase "a customer is removed, and what the viewer may do is nothing" <| fun () ->
            let m0 = signedIn admin |> send [ select 3 ]
            let c = (Model.selected m0).Value
            let m = m0 |> send [ RemoveCustomer ]
            Expect.equal (cmp m).Length ((cmp m0).Length - 1) "one less"
            Expect.isFalse ((cmp m) |> Array.exists (fun x -> x.Id = c.Id)) "that one"
            Expect.equal m.Outbox [ Drop c.Id ] "kept as a removal"
            Expect.equal (Model.selected m) None "nothing is selected any more"
            let v = signedIn viewer |> send [ select 0; RemoveCustomer; SetStatus Churned ] |> send (typed NewName "X" @ typed NewEmail "x@y.co" @ [ AddCustomer ])
            Expect.equal (cmp v).Length (cmp (signedIn viewer)).Length "a viewer changes nothing"
            Expect.equal v.Outbox [] "and nothing is kept"
        testCase "what the host had kept is taken up: the settings and the subscription, the customers with their changes; and what is flushed leaves the outbox" <| fun () ->
            let m0 = signedIn owner
            let s = { Dark = false; ProductEmails = false; WeeklyDigest = true; Subscription = { Plan = Team; Cadence = Yearly } }
            let m = m0 |> send [ Restored s ]
            Expect.equal (m.Preferences.Dark, m.Preferences.ProductEmails, m.Preferences.WeeklyDigest) (false, false, true) "the switches"
            Expect.equal (m.Subscription, m.Billing) (s.Subscription, Yearly) "what was bought, and the cadence the plans are priced at"
            Expect.equal m.Outbox [] "taking it up keeps nothing again"
            let seed = cmp m0
            let changed = { seed.[7] with Status = Churned; Left = Customers.last }
            let added = { seed.[0] with Id = 5000; Name = "Back Again" }
            let r = m0 |> send [ Reloaded [ Put changed; Put added; Drop seed.[2].Id ] ]
            Expect.equal (cmp r).Length seed.Length "one added, one removed"
            Expect.equal ((cmp r) |> Array.find (fun c -> c.Id = changed.Id)) changed "the changed one"
            Expect.isTrue ((cmp r) |> Array.exists (fun c -> c.Id = 5000)) "the new one"
            Expect.equal r.Outbox [] "and nothing is kept again"
            Expect.equal ((m0 |> send [ select 1; SetStatus Churned; Flushed ]).Outbox) [] "flushed"
        testCase "a customer that was changed since the page was opened is not replaced by the older record that the store answers with later" <| fun () ->
            let m0 = signedIn owner |> send [ select 0 ]
            let c = (Model.selected m0).Value
            let older = { c with Status = (if c.Status = Active then Trial else Active) }
            let m = m0 |> send [ SetStatus Churned ] |> send [ Reloaded [ Put older ] ]
            Expect.equal ((cmp m) |> Array.find (fun x -> x.Id = c.Id)).Status Churned "the change of this session stands"
            let other = (cmp m0).[5]
            let m2 = m |> send [ Reloaded [ Put { other with Seats = other.Seats + 7 } ] ]
            Expect.equal ((cmp m2) |> Array.find (fun x -> x.Id = other.Id)).Seats (other.Seats + 7) "one that was not touched takes what the store had"
        testCase "the settings, the changes and the model that took them up, through a directory of files: what a desktop keeps" <| fun () ->
            let dir = System.IO.Path.Combine(System.IO.Path.GetTempPath(), "saas-" + System.Guid.NewGuid().ToString("N"))
            try
                let store = FSharp.Wasm.Store.Store.prefixed "saas/" (FSharp.Wasm.Store.Files.FileStore.create dir)
                let m = signedIn owner |> send [ select 2; SetStatus Churned ] |> send (typed NewName "Kept Co" @ typed NewEmail "k@kept.example" @ [ AddCustomer; Dark false; Billed Yearly ])
                for c in List.rev m.Outbox do Expect.equal (answer (Persist.Repository.save store c)) (Ok()) "a change is kept"
                let settings = { Dark = m.Preferences.Dark; ProductEmails = m.Preferences.ProductEmails; WeeklyDigest = m.Preferences.WeeklyDigest; Subscription = m.Subscription }
                Expect.equal (answer (store.Save "settings" (Persist.encodeSettings settings))) (Ok()) "settings are kept"
                // a new run: a fresh model takes up what the files hold
                let reopened =
                    match answer (Persist.Repository.load store), answer (store.Load "settings") with
                    | Ok changes, Ok(Some text) -> fresh () |> send [ Reloaded changes; Restored((Persist.decodeSettings text) |> Result.defaultWith failwith) ]
                    | a, b -> failwithf "%A %A" a b
                Expect.equal (cmp reopened) (cmp m) "the same customers, in the same order"
                Expect.equal reopened.Preferences.Dark false "and the switch"
            finally (if System.IO.Directory.Exists dir then System.IO.Directory.Delete(dir, true))
    ]

let suites : Test list = [ money; auth; plans; customerTests; rowTests; signIn; workspaceModel; persistence; scene ]
