namespace Saas

open FSharp.Math
open FSharp.Wasm.Edit
open FSharp.Gui

type Page =
    | Dashboard
    | CustomersPage
    | PlansPage
    | SettingsPage

/// The text fields of the product: the page that has the focus tells which one a typed character belongs to.
type Field =
    | Email
    | Password
    | Search
    | Name
    /// the name and the email of a customer that is being made
    | NewName
    | NewEmail

module Field =
    let id (f: Field) : string =
        match f with
        | Email -> "signin/email"
        | Password -> "signin/password"
        | Search -> "customers/search"
        | Name -> "settings/name"
        | NewName -> "customers/new/name"
        | NewEmail -> "customers/new/email"

    let ofId (s: string) : Field option = [ Email; Password; Search; Name; NewName; NewEmail ] |> List.tryFind (fun f -> id f = s)

/// What the host gives the product: the workspace that is signed in to (its people, what it uses, what it has bought, its customers).  A real host fetches them after the sign-in; the demo makes them up.
type Workspace =
    { Name: string
      Members: User list
      Used: Quota
      Subscription: Subscription
      Customers: Customer[] }

/// What the host gives the product to run on: who may sign in (`Provider`), which accounts the sign-in page offers (the demo's; a product offers none), what it does with a file it makes (`Download`: a name and the text; a browser hands it to the person), and the workspace.
/// What the product asks of its host: the provider of the sign-in, the demo accounts, a file to save, the clipboard (a copy puts text on it; a paste asks for its text, which comes back as `Pasted`) and the data.
type Env =
    { Provider: Auth.Provider
      Hints: Credentials list
      Download: string -> string -> unit
      Copy: string -> unit
      Paste: Field -> unit
      Workspace: Workspace }

type Preferences = { Name: string; Dark: bool; ProductEmails: bool; WeeklyDigest: bool }

type Model =
    { User: User option
      Email: string
      Password: string
      Reveal: bool
      /// the attempts that have failed since the last sign-in
      Failures: int
      Error: AuthError option
      Page: Page
      /// Shift is held: the host's `UiState` tracks it and tells the product
      Shift: bool
      /// the caret and the anchor of the field that was last written into: another field starts with its caret at the end
      Cursor: (Field * int * int) option
      Window: Vec2
      Drawer: bool
      Scroll: float32
      Workspace: Workspace
      /// the places in `Workspace.Customers` of the rows that the data view shows, in their order
      Rows: int[]
      Search: string
      /// the customer that is being made
      NewName: string
      NewEmail: string
      /// what was done to the customers and is not yet handed to the host to keep, the newest first (the host takes it with `Flushed`)
      Outbox: Change list
      /// the customers that were made, changed or removed in this session: what the host had kept of them is older and does not replace them
      Touched: Set<int>
      StatusFilter: Status option
      Sort: (int * bool) option
      Grid: Grid.State
      Subscription: Subscription
      /// the cadence that the plans are priced at on the page: not the one that is bought until a plan is chosen
      Billing: Cadence
      /// the plan that a move was refused for, and what stood in its way
      Refused: (PlanId * Blocker list) option
      Preferences: Preferences
      /// the chart that the pointer is over, and where
      Hover: (string * Vec2) option
      /// what the last thing that was done says, in the status bar
      Said: string }

type Msg =
    | Gui of UiMsg
    | Fit of Vec2
    | Typed of Field * string
    /// a press or a drag in a field put the caret at a character boundary (and, dragging, extended the selection)
    | Caret of Field * int * bool
    /// the text the host's clipboard held, for the field that asked for it
    | Pasted of Field * string
    | Pressed of Field option * string
    | Fill of Credentials
    | Reveal of bool
    | SignIn
    | SignOut
    | Go of Page
    | Drawer of bool
    | Scrolled of float32
    | Filter of Status option
    /// the customers of the data view, as they are shown now, as a CSV file
    | Export
    | SortBy of int
    | GridState of Grid.State
    | Billed of Cadence
    | Choose of PlanId
    | Dark of bool
    | ProductEmails of bool
    | WeeklyDigest of bool
    | Hovered of string * Vec2 option
    /// the customer in the two fields is made (a name, and an email that is one)
    | AddCustomer
    /// the status of the selected customer
    | SetStatus of Status
    | RemoveCustomer
    /// what the host had kept: the switches and the subscription, the changes made to the customers
    | Restored of Settings
    | Reloaded of Change list
    /// the host has taken what the outbox held
    | Flushed
    /// something for the status bar that the host knows (the changes could not be kept)
    | Notify of string

module Model =

    let nameLimit : int = 40
    let searchLimit : int = 60

    let private same (a: Vec2) (b: Vec2) : bool = a.X = b.X && a.Y = b.Y

    let init (w: Workspace) : Model =
        { User = None; Email = ""; Password = ""; Reveal = false; Failures = 0; Error = None
          Page = Dashboard; Shift = false; Cursor = None; Window = Vec2.zero; Drawer = false; Scroll = 0.0f
          Workspace = w; Rows = Customers.rows w.Customers "" None None; Search = ""; NewName = ""; NewEmail = ""; Outbox = []; Touched = Set.empty; StatusFilter = None; Sort = None; Grid = Grid.start
          Subscription = w.Subscription; Billing = w.Subscription.Cadence; Refused = None
          Preferences = { Name = ""; Dark = true; ProductEmails = true; WeeklyDigest = false }
          Hover = None; Said = "" }

    /// What the host keeps of the model besides the customers: the switches and the subscription.
    let settings (m: Model) : Settings =
        { Dark = m.Preferences.Dark; ProductEmails = m.Preferences.ProductEmails; WeeklyDigest = m.Preferences.WeeklyDigest; Subscription = m.Subscription }

    /// The customer under the selected cell of the data view.
    let selected (m: Model) : Customer option =
        match m.Grid.Selected with
        | Some(row, _) when row >= 0 && row < m.Rows.Length -> Some m.Workspace.Customers.[m.Rows.[row]]
        | _ -> None

    let can (m: Model) (p: Permission) : bool =
        match m.User with
        | Some u -> Auth.can u.Role p
        | None -> false

    /// The rows of the data view for the search, the status and the sort that the model has now, from the top.
    let private refresh (m: Model) : Model =
        { m with Rows = Customers.rows m.Workspace.Customers m.Search m.StatusFilter m.Sort; Grid = Grid.start }

    let private limited (n: int) (s: string) : string = if s.Length > n then s.Substring(0, n) else s

    let private textOf (m: Model) (f: Field) : string =
        match f with
        | Email -> m.Email
        | Password -> m.Password
        | Search -> m.Search
        | Name -> m.Preferences.Name
        | NewName -> m.NewName
        | NewEmail -> m.NewEmail

    let private limitOf (f: Field) : int =
        match f with
        | Email -> 254
        | Password -> 128
        | Search -> searchLimit
        | Name -> nameLimit
        | NewName -> nameLimit
        | NewEmail -> 254

    /// The line of text of a field: its text with the caret and the selection that were last made in it (a field that was not written into yet has its caret at the end).
    let buf (m: Model) (f: Field) : TextBuf =
        let t = textOf m f
        match m.Cursor with
        | Some(g, caret, anchor) when g = f -> { Text = t; Caret = min caret t.Length; Anchor = min anchor t.Length }
        | _ -> TextBuf.create t

    /// A field after what its line of text became: the text as far as the field takes it, the caret and the selection kept, and what depends on the text (the rows of the search, the error of a
    /// sign-in that is being written again) brought up to date.
    let private store (f: Field) (b: TextBuf) (m: Model) : Model =
        let t = limited (limitOf f) b.Text
        let m = { m with Cursor = Some(f, min b.Caret t.Length, min b.Anchor t.Length) }
        match f with
        | Email -> { m with Email = t; Error = None }
        | Password -> { m with Password = t; Error = None }
        | Search -> refresh { m with Search = t }
        | Name -> { m with Preferences = { m.Preferences with Name = t } }
        | NewName -> { m with NewName = t }
        | NewEmail -> { m with NewEmail = t }

    /// What was bought and what was chosen stay when the person goes (a server keeps them); what the person typed and where they were do not.
    let private signedOut (m: Model) : Model =
        { init { m.Workspace with Subscription = m.Subscription } with Window = m.Window; Preferences = { m.Preferences with Name = "" }; Said = "Signed out." }

    let private credentials (m: Model) : Credentials = { Email = m.Email; Password = m.Password }

    let private signIn (env: Env) (m: Model) : Model =
        match Auth.signIn env.Provider m.Failures (credentials m) with
        | Ok user ->
            { m with User = Some user; Password = ""; Failures = 0; Error = None; Page = Dashboard; Scroll = 0.0f; Said = "Signed in."
                     Preferences = { m.Preferences with Name = user.Name } }
        | Error e -> { m with Password = ""; Error = Some e; Failures = (if e = WrongCredentials then m.Failures + 1 else m.Failures) }

    let private sortBy (col: int) (m: Model) : Model =
        let next =
            match m.Sort with
            | Some(c, true) when c = col -> Some(col, false)
            | Some(c, false) when c = col -> None
            | _ -> Some(col, true)
        refresh { m with Sort = next }

    let private choose (target: PlanId) (m: Model) : Model =
        if not (can m ManageBilling) then m
        else
            match Plans.change m.Workspace.Used target m.Billing with
            | Ok s -> { m with Subscription = s; Refused = None; Said = "Subscribed to " + (Plans.find target).Name + ", " + (if s.Cadence = Yearly then "billed yearly." else "billed monthly.") }
            | Error bs -> { m with Refused = Some(target, bs) }

    // ── customers: made, changed, removed ──

    let private cleared (m: Model) : Model = { m with NewName = ""; NewEmail = ""; Cursor = None }

    /// The data view of the customers as they are now, with the customer `id` selected (nothing when it is not shown: a filter can hide it).
    let private showing (id: int option) (m: Model) : Model =
        let m = { m with Rows = Customers.rows m.Workspace.Customers m.Search m.StatusFilter m.Sort; Grid = Grid.start }
        match id |> Option.bind (fun i -> m.Rows |> Array.tryFindIndex (fun r -> m.Workspace.Customers.[r].Id = i)) with
        // the row is brought into view: a couple of rows above it, as the grid clamps what lies past its end
        | Some row -> { m with Grid = { m.Grid with Selected = Some(row, 0); OffsetY = float32 (max 0 (row - 2)) * Grid.metrics.RowHeight } }
        | None -> m

    let private withCustomers (cs: Customer[]) (m: Model) : Model = { m with Workspace = { m.Workspace with Customers = cs } }

    /// A customer made from the two fields: a trial of the Pro plan that started this month.  What is missing is told in the status bar and nothing is made.
    let private addCustomer (m: Model) : Model =
        let name, email = m.NewName.Trim(), m.NewEmail.Trim()
        if not (can m EditData) then { m with Said = "Your role does not change the customers." }
        elif name = "" then { m with Said = "The customer needs a name." }
        elif not (Auth.validEmail email) then { m with Said = "The customer needs an email address." }
        else
            let id = (m.Workspace.Customers |> Array.fold (fun top c -> max top c.Id) 0) + 1
            let customer = { Id = id; Name = name; Email = email; Country = "–"; Plan = Pro; Seats = 1; Status = Trial; Since = Customers.last; Left = -1 }
            let m = withCustomers (Array.append m.Workspace.Customers [| customer |]) { m with Search = ""; StatusFilter = None; Outbox = Put customer :: m.Outbox; Touched = m.Touched.Add id }
            let shown = cleared m |> showing (Some id)
            { shown with Said = "Added " + name + " as a trial." }

    let private change (f: Customer -> Customer) (said: Customer -> string) (m: Model) : Model =
        match selected m with
        | Some c when can m EditData ->
            let c' = f c
            if c' = c then m
            else
                let cs = m.Workspace.Customers |> Array.map (fun x -> if x.Id = c.Id then c' else x)
                let shown = withCustomers cs { m with Outbox = Put c' :: m.Outbox; Touched = m.Touched.Add c.Id } |> showing (Some c.Id)
                { shown with Said = said c' }
        | _ -> m

    let private setStatus (s: Status) (m: Model) : Model =
        change (fun c -> { c with Status = s; Left = (if s = Churned then Customers.last else -1) })
               (fun c -> c.Name + " is " + (Customers.statusName s).ToLowerInvariant() + ".") m

    let private removeCustomer (m: Model) : Model =
        match selected m with
        | Some c when can m EditData ->
            let cs = m.Workspace.Customers |> Array.filter (fun x -> x.Id <> c.Id)
            let shown = withCustomers cs { m with Outbox = Drop c.Id :: m.Outbox; Touched = m.Touched.Add c.Id } |> showing None
            { shown with Said = "Removed " + c.Name + "." }
        | _ -> m

    /// What the host had kept, taken up: the switches and the subscription (what is bought is what was bought), or the customers with the changes made to them.
    let private restored (s: Settings) (m: Model) : Model =
        { m with
            Subscription = s.Subscription; Billing = s.Subscription.Cadence
            Preferences = { m.Preferences with Dark = s.Dark; ProductEmails = s.ProductEmails; WeeklyDigest = s.WeeklyDigest } }

    let private reloaded (changes: Change list) (m: Model) : Model =
        // a customer that was changed since the page was opened is what the person made of it; the record that the store had is older
        match changes |> List.filter (fun c -> not (m.Touched.Contains(Persist.idOf c))) with
        | [] -> m
        | older -> showing None (withCustomers (Persist.apply older m.Workspace.Customers) m)

    /// A key of the keyboard in a text field: what is not text is the line's (`TextBuf.key`: the arrows, Backspace, Delete, Home, End, Ctrl for a word, Ctrl+A) with the clipboard of the host
    /// (`TextBuf.keyWith`), or the field's own (Enter, Escape).  A hidden password is never put on the clipboard, and not cut.  Typed characters are `Typed`.
    let private pressed (env: Env) (f: Field) (key: string) (m: Model) : Model =
        let hidden = f = Password && not m.Reveal
        match f, key with
        | Password, "Enter" -> signIn env m
        | Email, "Enter" -> m
        | Search, "Escape" -> store Search (TextBuf.create "") m
        | NewName, "Enter" | NewEmail, "Enter" -> addCustomer m
        | _, ("Ctrl+C" | "Ctrl+X") when hidden -> m
        | _ -> (match TextBuf.keyWith env.Copy (fun () -> env.Paste f) m.Shift key (buf m f) with Some next -> store f next m | None -> m)

    let update (env: Env) (m: Model) (msg: Msg) : Model =
        match msg with
        | Gui(UiMsg.Shift v) -> { m with Shift = v }
        | Gui _ -> m
        | Fit size -> if same size m.Window then m else { m with Window = size }
        | Typed(f, text) -> store f (TextBuf.typed text (buf m f)) m
        | Caret(f, i, extend) -> { m with Cursor = (let b = TextBuf.moveTo i extend (buf m f) in Some(f, b.Caret, b.Anchor)) }
        | Pasted(f, text) -> store f (TextBuf.insert text (buf m f)) m
        | Pressed(Some f, key) -> pressed env f key m
        | Pressed(None, _) -> m
        | Fill c -> { m with Email = c.Email; Password = c.Password; Error = None }
        | Reveal v -> { m with Reveal = v }
        | SignIn -> signIn env m
        | SignOut -> signedOut m
        | Go p -> { m with Page = p; Drawer = false; Scroll = 0.0f; Hover = None; Refused = None; Billing = m.Subscription.Cadence }
        | Drawer open' -> { m with Drawer = open' }
        | Scrolled v -> { m with Scroll = v }
        | Filter s -> refresh { m with StatusFilter = s }
        | Export ->
            env.Download "customers.csv" (Customers.csv m.Workspace.Customers m.Rows)
            { m with Said = "Exported " + string m.Rows.Length + (if m.Rows.Length = 1 then " customer" else " customers") + " as customers.csv." }
        | SortBy col -> sortBy col m
        | GridState s -> { m with Grid = s }
        | Billed c -> { m with Billing = c; Refused = None }
        | Choose p -> choose p m
        | Dark v -> { m with Preferences = { m.Preferences with Dark = v } }
        | ProductEmails v -> { m with Preferences = { m.Preferences with ProductEmails = v } }
        | WeeklyDigest v -> { m with Preferences = { m.Preferences with WeeklyDigest = v } }
        | Hovered(chart, Some p) -> { m with Hover = Some(chart, p) }
        | Hovered(chart, None) -> (match m.Hover with Some(c, _) when c = chart -> { m with Hover = None } | _ -> m)
        | AddCustomer -> addCustomer m
        | SetStatus s -> setStatus s m
        | RemoveCustomer -> removeCustomer m
        | Restored s -> restored s m
        | Reloaded changes -> reloaded changes m
        | Flushed -> { m with Outbox = [] }
        | Notify text -> { m with Said = text }

    /// Where the keyboard focus goes when a message has changed what the page asks for: to the password after a refused sign-in, to the address when the sign-in page comes back.
    let focusRequest (before: Model) (after: Model) : string option =
        if before.User.IsSome && after.User.IsNone then Some(Field.id Email)
        elif after.Error.IsSome && before.Error <> after.Error then Some(Field.id Password)
        else None
