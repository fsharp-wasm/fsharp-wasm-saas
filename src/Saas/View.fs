namespace Saas

open FSharp.Math
open FSharp.Graphics.Core
open FSharp.Graphics.Scene
open FSharp.Graphics.SceneDsl
open FSharp.Graphics.Charts
open FSharp.Graphics.Icons
open FSharp.Graphics.Plot
open FSharp.Wasm.Icons
open FSharp.Wasm.Frame
open FSharp.Gui

/// What the pages draw.  A page is a function of the model and of the width it has; it is laid out from its own origin, and the shell puts it where it goes.
module View =

    let private pad : float32 = 16.0f
    let private spacing : float32 = 16.0f

    /// A window narrower than this is a phone held upright (the shell's own limit).
    let private narrow (w: float32) : bool = w < Shell.compactBelow

    let private drawn (g: Icon) (size: float32) (c: Color) : Scene = IconScene.view size c g

    let private text (ui: Ui<Msg>) (size: float32) (c: Color) (s: string) : Scene = Text(s, Ui.textStyle ui size c)

    let private measure (ui: Ui<Msg>) (s: Scene) : float32 = (Ui.normalize ui s |> snd).Y

    /// Cards in rows of `cols`, each row as high as its highest card.  A card is its body and its foot (what is pressed at the end of it): the feet of a row stand on one line, however long the bodies
    /// are.  The scene and its height.
    let private cards (ui: Ui<Msg>) (w: float32) (cols: int) (contents: (Scene * Scene) list) : Scene * float32 =
        let th = ui.Theme
        let inner = 16.0f
        let between = 10.0f
        let cw = (w - spacing * float32 (cols - 1)) / float32 cols
        let items = contents |> List.map (fun (body, foot) -> Ui.normalize ui body, Ui.normalize ui foot) |> Array.ofList
        let placed = ResizeArray<Scene>()
        let mutable y = 0.0f
        let mutable r = 0
        while r * cols < items.Length do
            let upto = min items.Length ((r + 1) * cols)
            let mutable bodyH = 0.0f
            let mutable footH = 0.0f
            for i in r * cols .. upto - 1 do
                bodyH <- max bodyH (snd (fst items.[i])).Y
                footH <- max footH (snd (snd items.[i])).Y
            let h = bodyH + (if footH > 0.0f then between + footH else 0.0f)
            for i in r * cols .. upto - 1 do
                let x = float32 (i - r * cols) * (cw + spacing)
                placed.Add(
                    Group [ rectangle { bounds x y cw (h + 2.0f * inner); radius 10.0f; fill th.Surface; stroke th.Border 1.0f }
                            shift (x + inner) (y + inner) (fst (fst items.[i]))
                            shift (x + inner) (y + inner + bodyH + between) (fst (snd items.[i])) ])
            y <- y + h + 2.0f * inner + spacing
            r <- r + 1
        Group(List.ofSeq placed), max 0.0f (y - spacing)

    /// A page that scrolls when it is higher than its window.
    let private scrolled (ui: Ui<Msg>) (m: Model) (name: string) (width: float32) (height: float32) (content: Scene) : Scene =
        let extent = measure ui content
        ScrollView.viewNamed ui "page" name { Width = width; Height = height; Offset = m.Scroll; OnScroll = fun v -> ui.Send(Scrolled v) }
            (Group [ rectangle { bounds 0.0f 0.0f width (extent + 2.0f * pad); fill Color.Transparent }; shift pad pad content ])

    let private button (ui: Ui<Msg>) (id: string) (label: string) (variant: Button.Variant) (width: float32 voption) (enabled: bool) (msg: Msg) : Scene =
        Button.view ui id { Button.make label (fun () -> ui.Send msg) with Variant = variant; Width = width; Disabled = not enabled }

    // ── sign-in ──────────────────────────────────────────────────────────────

    let private mark (ui: Ui<Msg>) (side: float32) : Scene =
        Group [ rectangle { bounds 0.0f 0.0f side side; radius (side * 0.25f); fill ui.Theme.Accent }
                shift (side * 0.2f) (side * 0.2f) (drawn Lucide.cloud (side * 0.6f) ui.Theme.OnAccent) ]

    /// A text field of the product: its text as it is shown (a hidden password is stars of the same length, so the caret and the selection are at the same places), with the caret and the selection of
    /// its line of text; a press places the caret and a drag extends the selection.
    let private input (ui: Ui<Msg>) (m: Model) (f: Field) (name: string) (placeholder: string) (shown: string) (w: float32) : Scene =
        let b = Model.buf m f
        TextField.viewEditing ui (Field.id f) name ignore (fun i extend -> ui.Send(Caret(f, i, extend)))
            { Value = shown; Placeholder = placeholder; Width = w; Height = 0.0f; Caret = b.Caret; Anchor = b.Anchor; Active = false }

    let private field (ui: Ui<Msg>) (m: Model) (f: Field) (label: string) (shown: string) (w: float32) : Scene =
        column { gap 6
                 child (Label.view ui Label.Caption label)
                 child (input ui m f label "" shown w) }

    let private signIn (ui: Ui<Msg>) (env: Env) (m: Model) (window: Vec2) : Scene =
        let th = ui.Theme
        let w = min 400.0f (window.X - 2.0f * pad)
        let cw = w - 40.0f
        let masked = if m.Reveal then m.Password else System.String('*', m.Password.Length)
        // what is wrong is said to the screen reader at once, where the sighted person sees the pill; what was done (the sign-out) is said politely, and an error replaces it
        let message =
            match m.Error, m.Said with
            | Some e, _ -> Some(Auth.message e, Live.Assertive, Shell.Alert)
            | None, said when said <> "" -> Some(said, Live.Polite, Shell.Info)
            | None, _ -> None
        let error =
            match message with
            | Some(text, live, tone) -> Semantic({ Semantics.create "signin/message" Role.StaticText text with Live = live }, fst (Shell.pill ui { Text = text; Tone = tone }))
            | None -> Empty
        // the line is there before the error is: the card does not jump when it shows
        let errorSlot = Group [ rectangle { bounds 0.0f 0.0f 1.0f 24.0f; fill Color.Transparent }; error ]
        let accounts =
            [ for c in env.Hints ->
                let role = (match env.Workspace.Members |> List.tryFind (fun u -> u.Email = c.Email) with Some u -> Auth.roleName u.Role | None -> c.Email)
                button ui ("signin/demo/" + role) role Button.Secondary ValueNone true (Fill c) ]
        let demo =
            if accounts.IsEmpty then Empty
            else
                column { gap 8
                         // two short lines: the text of a label does not wrap, and the card is as wide as a phone allows
                         child (Label.view ui Label.Caption "Demo accounts, all made up.")
                         child (Label.view ui Label.Caption "Press one to fill the form.")
                         children [ for line in accounts |> List.chunkBySize (if narrow window.X then 2 else accounts.Length) -> row { gap 8; children line } ] }
        let form =
            column { gap 14
                     child (row { gap 12; align Center; child (mark ui 36.0f); child (Label.view ui Label.Heading "Sign in to Cumulus") })
                     child (field ui m Email "Email" m.Email cw)
                     child (field ui m Password "Password" masked cw)
                     child (CheckBox.view ui "signin/reveal" "Show the password" m.Reveal (fun v -> ui.Send(Reveal v)))
                     child errorSlot
                     child (button ui "signin/submit" "Sign in" Button.Primary (ValueSome cw) true SignIn)
                     child demo }
        let body, extent = Ui.normalize ui form
        let h = extent.Y + 40.0f
        let card = Group [ rectangle { bounds 0.0f 0.0f w h; radius 12.0f; fill th.Surface; stroke th.Border 1.0f }; shift 20.0f 20.0f body ]
        let top = max pad ((window.Y - h) * 0.4f)
        let page = Group [ rectangle { bounds 0.0f 0.0f window.X (max window.Y (h + 2.0f * pad)); fill th.Background }; shift ((window.X - w) * 0.5f) top card ]
        ScrollView.viewNamed ui "page" "Sign in" { Width = window.X; Height = window.Y; Offset = m.Scroll; OnScroll = fun v -> ui.Send(Scrolled v) } page

    // ── dashboard ────────────────────────────────────────────────────────────

    let private chart (ui: Ui<Msg>) (m: Model) (id: string) (spec: Spec) (w: float32) (h: float32) : Scene =
        let pointer = match m.Hover with Some(c, p) when c = id -> Some p | _ -> None
        Chart.view ui [] pointer (fun p -> ui.Send(Hovered(id, p))) ignore spec w h

    let private dollars (cents: int64) : float = float cents / 100.0

    let private dashboard (ui: Ui<Msg>) (m: Model) (w: float32) : Scene =
        let cs = m.Workspace.Customers
        let k = Customers.kpis cs
        let series = Customers.mrrSeries cs
        let recent = [| Customers.last - 11 .. Customers.last |]
        let ct = ChartTheme.ofTheme ui.Theme
        let growth = if k.MrrBefore = 0L then 0 else int ((k.Mrr - k.MrrBefore) * 1000L / k.MrrBefore)
        let kpis =
            [ "Monthly recurring revenue", Money.compact k.Mrr, Money.percentChange growth + " on last month", (if growth < 0 then Tone.Warning else Tone.Normal), recent |> Array.map (fun i -> float32 (dollars series.[i]))
              "Active customers", Format.count (int64 k.Active), Format.count (int64 k.Trials) + " on trial", Tone.Normal, [||]
              "Churn, last month", Money.percent k.ChurnTenths, "of the customers that paid", (if k.ChurnTenths > 30 then Tone.Warning else Tone.Normal), [||]
              "Customers lost", Format.count (int64 k.Churned), "since " + Customers.monthLabel 0, Tone.Normal, [||] ]
        let cols = if w >= 760.0f then 4 elif w >= 480.0f then 2 else 1
        let kw = (w - spacing * float32 (cols - 1)) / float32 cols
        let kh = 96.0f
        let tiles = Group [ for i in 0 .. kpis.Length - 1 ->
                              let (name, value, change, tone, history) = kpis.[i]
                              shift (float32 (i % cols) * (kw + spacing)) (float32 (i / cols) * (kh + spacing)) (Instruments.kpi ct ("dashboard/" + string i) kw kh name value change tone history) ]
        let mrr =
            Plot.create |> Plot.title "Monthly recurring revenue" |> Plot.subtitle "last 12 months"
            |> Plot.categories (recent |> Array.map Customers.monthLabel) |> Plot.area "MRR" (recent |> Array.map (fun i -> dollars series.[i]))
            |> Plot.yAxis (fun a -> { a with Format = Some(fun _ v -> Money.compact (int64 (v * 100.0))) })
        let byStatus =
            Plot.create |> Plot.title "Customers" |> Plot.subtitle "by status" |> Plot.categories [ "Active"; "Trial"; "Churned" ]
            |> Plot.donut "Customers" [ float k.Active; float k.Trials; float k.Churned ] |> Plot.legend LegendBottom
        let ch = 300.0f
        let charts =
            if narrow w || w < 760.0f then
                column { gap spacing; child (chart ui m "mrr" mrr w ch); child (chart ui m "status" byStatus w ch) }
            else
                let mw = (w - spacing) * 0.62f
                row { gap spacing; child (chart ui m "mrr" mrr mw ch); child (chart ui m "status" byStatus (w - spacing - mw) ch) }
        column { gap spacing
                 child tiles
                 child charts }

    // ── customers ────────────────────────────────────────────────────────────

    let private customers (ui: Ui<Msg>) (m: Model) (a: Rect) : Scene =
        let th = ui.Theme
        let cs = m.Workspace.Customers
        let w = a.W - 2.0f * pad
        let phone = w < 520.0f
        let chip (label: string) (status: Status option) =
            button ui ("customers/status/" + label) label (if m.StatusFilter = status then Button.Primary else Button.Secondary) ValueNone true (Filter status)
        let search = input ui m Search "Search customers" "Search by name or email" m.Search (if phone then w else 280.0f)
        let chips = row { gap 8; children [ chip "All" None; chip "Active" (Some Active); chip "Trial" (Some Trial); chip "Churned" (Some Churned) ] }
        let count = Label.view ui Label.Muted (Format.count (int64 m.Rows.Length) + " of " + Format.count (int64 cs.Length) + " customers")
        let export = button ui "customers/export" "Export CSV" Button.Secondary ValueNone (m.Rows.Length > 0) Export
        let bar = if phone then column { gap 8; child search; child chips; child export; child count } else row { gap 12; align Center; child search; child chips; child export; child count }
        // who may change the customers can make one: a name and an email, and the button
        let editor = Model.can m EditData
        let make =
            if not editor then Empty
            else
                let fw = if phone then w else 230.0f
                let name = input ui m NewName "New customer's name" "Name" m.NewName fw
                let email = input ui m NewEmail "New customer's email" "Email" m.NewEmail fw
                let add = button ui "customers/add" "Add customer" Button.Primary ValueNone (m.NewName.Trim() <> "" && Auth.validEmail (m.NewEmail.Trim())) AddCustomer
                if phone then column { gap 8; child name; child email; child add } else row { gap 12; align Center; child name; child email; child add }
        let barH = measure ui bar + (if editor then spacing + measure ui make else 0.0f)
        let detail =
            match Model.selected m with
            | Some c ->
                let status (label: string) (s: Status) = button ui ("customers/set/" + label) label (if c.Status = s then Button.Primary else Button.Secondary) ValueNone (editor && c.Status <> s) (SetStatus s)
                let actions =
                    if not editor then Empty
                    else row { gap 8; align Center
                               child (Label.view ui Label.Muted "Status")
                               children [ status "Active" Active; status "Trial" Trial; status "Churned" Churned ]
                               child (button ui "customers/remove" "Remove" Button.Danger ValueNone true RemoveCustomer) }
                column { gap 6
                         child (Label.view ui Label.Heading c.Name)
                         child (Label.view ui Label.Muted (c.Email + (if c.Left >= 0 then "  ·  left in " + Customers.monthLabel c.Left else "")))
                         child actions }
            | None -> Label.view ui Label.Muted (if m.Rows.Length = 0 then "No customer matches." else "Select a row to see the customer; press a column to sort by it.")
        let detailH = max 44.0f (measure ui detail)
        let gridH = max 120.0f (a.H - 2.0f * pad - barH - detailH - 2.0f * spacing)
        // a name and a country ("United Kingdom") fit in their column: a name that is cut looks like the one above it
        let metrics = if phone then { Grid.metrics with HeaderWidth = 176.0f; ColWidth = 120.0f } else { Grid.metrics with ColWidth = 128.0f }
        let grid =
            if m.Rows.Length = 0 then Empty
            else
                Grid.viewSorted ui "customers/grid" "Customers" m.Sort (fun c -> ui.Send(SortBy c))
                    { Frame = { Rows = m.Rows.Length; Cols = Customers.columns.Length; Width = w; Height = gridH; Metrics = metrics }
                      State = m.Grid; Corner = "Customer"
                      Row = (fun i -> { Label = cs.[m.Rows.[i]].Name; Level = 0; Group = false; Open = false })
                      Col = (fun c -> { Label = Customers.columns.[c]; Level = 0; Group = false; Open = false })
                      Cell = (fun r c -> let customer = cs.[m.Rows.[r]] in { Text = Customers.cell customer c; Muted = (c = 3 && Customers.mrr customer = 0L); Left = (c <> 2 && c <> 3) })
                      OnState = (fun s -> ui.Send(GridState s))
                      OnToggleRow = ignore; OnToggleCol = ignore; OnOpen = (fun _ _ -> ()) }
        shift pad pad (column { gap spacing; child bar; child make; child grid; child detail })

    // ── plans ────────────────────────────────────────────────────────────────

    let private perPeriod (cadence: Cadence) : string = if cadence = Yearly then "year" else "month"

    let private planCard (ui: Ui<Msg>) (m: Model) (w: float32) (plan: Saas.Plan) : Scene * Scene =
        let th = ui.Theme
        let seats = m.Workspace.Used.Seats
        let current = m.Subscription.Plan = plan.Id
        let bought = current && m.Subscription.Cadence = m.Billing
        let refused = match m.Refused with Some(p, bs) when p = plan.Id -> bs | _ -> []
        let seatPrice = Plans.perMonth plan m.Billing 1
        let total = Plans.price plan m.Billing seats
        let owner = Model.can m ManageBilling
        let feature (s: string) = row { gap 8; align Center; child (drawn Lucide.check 14.0f th.Success); child (Label.view ui Label.Body s) }
        let label =
            if bought then "Your plan"
            elif current then (if m.Billing = Yearly then "Bill yearly" else "Bill monthly")
            else "Choose " + plan.Name
        let hint =
            if not owner then "Only the owner changes the plan."
            elif not refused.IsEmpty then "Not possible yet: " + (refused |> List.map Plans.blockerText |> String.concat "; ") + "."
            else ""
        let body =
            column { gap 10
                     child (row { gap 8; align Center; child (Label.view ui Label.Heading plan.Name); childIf current (fst (Shell.pill ui { Text = "Current"; Tone = Shell.Good })) })
                     child (text ui (th.FontSize + 8.0f) th.Text (Money.usd seatPrice))
                     child (Label.view ui Label.Caption ("per member and month" + (if m.Billing = Yearly && plan.SeatCents > 0L then ", billed yearly" else "")))
                     child (Label.view ui Label.Muted (if plan.SeatCents = 0L then "Free for ever" else Money.usd total + " per " + perPeriod m.Billing + " for " + string seats + " members"))
                     children [ for f in Plans.features plan -> feature f ] }
        let foot =
            column { gap 6
                     child (button ui ("plans/" + plan.Name) label (if bought then Button.Secondary else Button.Primary) (ValueSome (w - 32.0f)) (owner && not bought) (Choose plan.Id))
                     childIf (hint <> "") (Label.view ui Label.Caption hint) }
        body, foot

    let private plans (ui: Ui<Msg>) (m: Model) (w: float32) : Scene =
        let used = m.Workspace.Used
        let cols = if w >= 820.0f then 3 else 1
        let cw = (w - spacing * float32 (cols - 1)) / float32 cols
        // three bars side by side share the card, and stand alone no wider than 360
        let barWidth (n: int) = min 360.0f ((w - 32.0f - 24.0f * float32 (n - 1)) / float32 n)
        let bar (n: int) (name: string) (value: int) (limit: int) =
            column { gap 4
                     child (Label.view ui Label.Caption (name + ": " + string value + " of " + string limit))
                     child (ProgressBar.viewNamed ui name (barWidth n) (min 1.0f (float32 value / float32 limit))) }
        let current = Plans.find m.Subscription.Plan
        let usage =
            column { gap 10
                     child (Label.view ui Label.Heading "What the workspace uses")
                     child (row { gap 24; children [ bar 3 "Members" used.Seats current.Limits.Seats; bar 3 "Projects" used.Projects current.Limits.Projects; bar 3 "Storage, GB" used.StorageGb current.Limits.StorageGb ] }) }
        let usageNarrow =
            column { gap 10
                     child (Label.view ui Label.Heading "What the workspace uses")
                     child (bar 1 "Members" used.Seats current.Limits.Seats)
                     child (bar 1 "Projects" used.Projects current.Limits.Projects)
                     child (bar 1 "Storage, GB" used.StorageGb current.Limits.StorageGb) }
        let billing =
            column { gap 6
                     child (Toggle.view ui "plans/yearly" ("Bill yearly and save " + string Plans.yearlyDiscountPercent + "%") (m.Billing = Yearly) (fun v -> ui.Send(Billed(if v then Yearly else Monthly))))
                     child (Label.view ui Label.Muted ("You are on " + current.Name + ", billed " + (if m.Subscription.Cadence = Yearly then "yearly" else "monthly") + ".")) }
        let planCards, _ = cards ui w cols [ for p in Plans.all -> planCard ui m cw p ]
        column { gap spacing
                 child billing
                 child planCards
                 child (fst (cards ui w 1 [ (if cols = 1 then usageNarrow else usage), Empty ])) }

    // ── settings ─────────────────────────────────────────────────────────────

    let private settings (ui: Ui<Msg>) (m: Model) (w: float32) : Scene =
        let p = m.Preferences
        let cw = min w 560.0f
        let section (title: string) (rows: Scene list) = column { gap 10; child (Label.view ui Label.Heading title); children rows }
        let member' (u: User) =
            let who = row { gap 12; align Center
                            child (drawn Lucide.user 18.0f ui.Theme.TextMuted)
                            child (Label.view ui Label.Body u.Name)
                            child (fst (Shell.pill ui { Text = Auth.roleName u.Role; Tone = (if u.Role = Owner then Shell.Info else Shell.Neutral) })) }
            // the address goes under the name where it would reach past the card
            if narrow w then column { gap 2; child who; child (shift 30.0f 0.0f (Label.view ui Label.Caption u.Email)) }
            else row { gap 12; align Center; child who; child (Label.view ui Label.Caption u.Email) }
        let sections =
            [ section "Profile" [ field ui m Name "Display name" p.Name (min 320.0f (cw - 32.0f))
                                  Label.view ui Label.Caption ("Signed in as " + (match m.User with Some u -> u.Email + ", " + Auth.roleName u.Role | None -> "nobody") + ".") ]
              section "Appearance" [ Toggle.view ui "settings/dark" "Dark theme" p.Dark (fun v -> ui.Send(Dark v)) ]
              section "Notifications" [ Toggle.view ui "settings/emails" "Product emails" p.ProductEmails (fun v -> ui.Send(ProductEmails v))
                                        Toggle.view ui "settings/digest" "Weekly digest" p.WeeklyDigest (fun v -> ui.Send(WeeklyDigest v)) ]
              section ("Members of " + m.Workspace.Name) [ for u in m.Workspace.Members -> member' u ] ]
        fst (cards ui cw 1 [ column { gap 24; children sections }, Empty ])

    // ── the workspace ────────────────────────────────────────────────────────

    let private brand (ui: Ui<Msg>) : Scene = mark ui 28.0f

    let private items (ui: Ui<Msg>) : Shell.NavItem list =
        let item (id: string) (title: string) (g: Icon) : Shell.NavItem = { Id = id; Title = title; Icon = drawn g 22.0f ui.Theme.TextMuted; Hint = ""; Badge = None }
        [ item "dashboard" "Dashboard" Lucide.layoutDashboard
          item "customers" "Customers" Lucide.users
          item "plans" "Plans" Lucide.creditCard
          item "settings" "Settings" Lucide.settings
          item "signout" "Sign out" Lucide.logOut ]

    let private pageId (p: Page) : string =
        match p with
        | Dashboard -> "dashboard"
        | CustomersPage -> "customers"
        | PlansPage -> "plans"
        | SettingsPage -> "settings"

    let private frame (ui: Ui<Msg>) (m: Model) (window: Vec2) (user: User) : Shell.Frame =
        let sub = Plans.find m.Subscription.Plan
        { Shell.make "Cumulus" (items ui) (pageId m.Page) (fun target ->
            match target with
            | "signout" -> ui.Send SignOut
            | "customers" -> ui.Send(Go CustomersPage)
            | "plans" -> ui.Send(Go PlansPage)
            | "settings" -> ui.Send(Go SettingsPage)
            | _ -> ui.Send(Go Dashboard)) with
            Subtitle = m.Workspace.Name
            Brand = brand ui
            Header = [ { Text = m.Preferences.Name; Tone = Shell.Neutral }; { Text = Auth.roleName user.Role; Tone = Shell.Info } ]
            Collapsed = window.X < 900.0f
            DrawerOpen = m.Drawer
            OnDrawer = (fun o -> ui.Send(Drawer o))
            Left = [ { Text = sub.Name + (if m.Subscription.Cadence = Yearly then ", yearly" else ", monthly"); Tone = Shell.Neutral } ]
            Right = (if m.Said = "" then [] else [ { Text = m.Said; Tone = Shell.Good } ])
            Announce = m.Said }

    let private workspace (ui: Ui<Msg>) (m: Model) (window: Vec2) (user: User) : Scene =
        let shell = frame ui m window user
        let a = Shell.content shell window
        let w = a.W - 2.0f * pad
        let page =
            match m.Page with
            | Dashboard -> scrolled ui m "Dashboard" a.W a.H (dashboard ui m w)
            | CustomersPage -> customers ui m a
            | PlansPage -> scrolled ui m "Plans" a.W a.H (plans ui m w)
            | SettingsPage -> scrolled ui m "Settings" a.W a.H (settings ui m w)
        Shell.view ui "shell" shell window page

    /// The whole window, with the handlers of the keyboard: what is typed goes to the field that has the focus.
    let view (ui: Ui<Msg>) (env: Env) (m: Model) (window: Vec2) : Scene =
        let focused = match ui.State.Focus with Some id -> Field.ofId id | None -> None
        let content, onKey =
            match m.User with
            | Some user ->
                let shell = frame ui m window user
                workspace ui m window user, (fun (k: string) -> if not (Shell.key shell k) then ui.Send(Pressed(focused, k)))
            | None -> signIn ui env m window, (fun (k: string) -> ui.Send(Pressed(focused, k)))
        Ui.rootText ui onKey (fun t -> match focused with Some f -> ui.Send(Typed(f, t)) | None -> ()) content
