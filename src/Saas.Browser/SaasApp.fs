/// The module that becomes SaasApp.wasm: the exports are what runtime/gfx.js (`mount`) calls, plus the counts and places that the page's tests read (a canvas has no DOM to read).
///   start()                         bind the canvas
///   onResize(w, h, ratio)           CSS size of the canvas and the device pixel ratio
///   onPointer(kind, x, y, button)   kind 0 down, 1 up, 2 move, 3 leave
///   onWheel(dx, dy)
///   onKey(kind)                     kind 0 down, 1 up; the key name is fetched with Gfx.pendingKey
///   onText()                        what the person typed (the character, as the platform made it), fetched with Gfx.pendingKey
///   onChord()                       a chord (Ctrl+C, Ctrl+V, Ctrl+Left ...), fetched with Gfx.pendingKey: the keys of a line of text and the clipboard's
///   frame(nowMs)                    build, resolve, draw (when the product changed, an event was taken: see CanvasHost.Frame)
module Saas.Browser.SaasApp

open FSharp.Math
open FSharp.Graphics.Core
open FSharp.Graphics.Scene
open FSharp.Graphics.Canvas
open FSharp.Gui
open FSharp.Wasm.Edit
open FSharp.Wasm.Store
open Saas

/// All mutable state of the page, in one object (a module-level `let mutable` is a wasm global; this keeps it together).
type Page() =
    let text = CanvasTextEngine() :> ITextEngine
    let host = CanvasHost text
    // the clipboard answers later: what it held comes back as a message of the product, for the field that asked
    let mutable dispatch : Msg -> unit = ignore
    let env =
        { Demo.env with
            Download = (fun name text -> Browser.Files.download name "text/csv" text)
            Copy = (fun t -> Browser.Clipboard.writeText t ignore ignore)
            Paste = (fun f -> Browser.Clipboard.readText (fun t -> dispatch (Pasted(f, t))) ignore) }
    let app = App.start text env Gfx.now
    do dispatch <- app.Dispatch
    let mutable seen = -1

    // what the product keeps, in the browser's storage: the switches and the subscription as one document that an autosave writes a moment after the last change, the customers that were made,
    // changed or removed as one record each, written when it happens
    let store = Browser.Stores.local |> Store.prefixed "saas/"
    let saver = Autosaver(store, "settings", 300.0, 3000.0, 0)
    let mutable settings = Model.settings app.Model
    let mutable stamp = 0
    let mutable told = ""

    member _.App = app
    member _.Writes = saver.Writes

    /// Take up what was kept.  A text that cannot be read is kept as `settings.refused` before the next change is written over it.
    member _.Open() =
        store.Load "settings" (fun r ->
            match r with
            | Ok(Some text) ->
                match Persist.decodeSettings text with
                | Ok s ->
                    app.Dispatch(Restored s)
                    settings <- Model.settings app.Model
                    saver.Reset stamp
                | Error e ->
                    store.Save "settings.refused" text ignore
                    app.Dispatch(Notify("The saved settings could not be read: " + e + ". They are kept as settings.refused."))
            | Ok None -> ()
            | Error e -> app.Dispatch(Notify("The saved settings could not be read: " + e + ".")))
        Persist.Repository.load store (fun r ->
            match r with
            | Ok changes -> app.Dispatch(Reloaded changes)
            | Error e -> app.Dispatch(Notify("The saved customers could not be read: " + e + ".")))

    /// The page is being left: what has not been written is written now.
    member _.Leave() = saver.Flush(fun () -> Persist.encodeSettings settings)
    member _.Resize(w: float32, h: float32, r: float32) = host.Resize(w, h, r)
    member _.Input(evt: InputEvent) = host.Input evt

    /// A chord of the host.  The field that has the focus knows what it holds, so the clipboard's chords are keys of the product (it puts a selection on the clipboard through `Env.Copy` and asks for
    /// a paste through `Env.Paste`); the others are keys of the line of text.
    member this.Chord(name: string) =
        let key =
            match TextBuf.chord name with
            | Chord.Copy -> "Ctrl+C"
            | Chord.Cut -> "Ctrl+X"
            | Chord.Paste -> "Ctrl+V"
            | Chord.Press k -> k
        this.Input(KeyDown key) |> ignore
    member _.Size = Vec2.create host.Width host.Height
    member _.Frame(nowMs: float) =
        let current = Model.settings app.Model
        if current <> settings then
            settings <- current
            stamp <- stamp + 1
        saver.Observe(stamp, nowMs, fun () -> Persist.encodeSettings settings)
        match saver.State with
        | Failed e when told <> e ->
            told <- e
            app.Dispatch(Notify("The settings could not be kept: " + e + "."))
        | Saved when told <> "" ->
            told <- ""
        | _ -> ()
        // what was done to the customers goes to the repository, oldest first, and leaves the outbox
        match app.Model.Outbox with
        | [] -> ()
        | pending ->
            app.Dispatch Flushed
            for change in List.rev pending do
                Persist.Repository.save store change (fun r -> match r with Error e -> app.Dispatch(Notify("A change of the customers could not be kept: " + e + ".")) | Ok() -> ())
        // the product changes in `app.Dispatch`, which a handler calls; this keeps the picture true whatever calls Dispatch
        if app.Version <> seen then
            seen <- app.Version
            host.Invalidate()
        host.Frame(nowMs, false, 0.0f, fun time size -> app.Build(time, size))

    /// The centre of the n-th element of a kind, as the scene is drawn now: where a test clicks.  The kinds: 0 a text box, 1 a button, 2 an item of the navigation, 3 a toggle or a check box,
    /// 4 the data view (its top left corner, not its centre: the cells are found from it), 5 the menu button of a phone.
    member this.Probe(kind: int, n: int) : Vec2 option =
        let scene = app.Build(0.0f, this.Size)
        let nodes = SemanticTree.collect (Resolve.resolve text 10000.0f scene)
        let wanted (s: Semantics) : bool =
            match kind with
            | 0 -> s.Role = Role.TextBox
            | 1 -> s.Role = Role.Button && not (s.Id.StartsWith "shell/")
            | 2 -> s.Role = Role.Tab && s.Id.StartsWith "shell/nav/"
            | 3 -> s.Role = Role.Switch || s.Role = Role.CheckBox
            | 4 -> s.Role = Role.Grid
            | _ -> s.Id = "shell/menu"
        let found = nodes |> Array.filter (fun n -> wanted n.Info && n.Visible)
        if n < 0 || n >= found.Length then None
        else
            let b = found.[n].Bounds
            Some(if kind = 4 then Vec2.create b.X b.Y else Vec2.create (b.X + b.W * 0.5f) (b.Y + b.H * 0.5f))

let private page = Page()

[<CompiledName("start")>]
let start () : unit =
    Gfx.init "gfx"
    page.Open()

/// The page is hidden or closed: what the autosave still waits to write is written at once.
[<CompiledName("onLeave")>]
let onLeave () : unit = page.Leave()

[<CompiledName("onResize")>]
let onResize (w: float) (h: float) (ratio: float) : unit = page.Resize(float32 w, float32 h, float32 ratio)

[<CompiledName("onPointer")>]
let onPointer (kind: int) (x: float) (y: float) (button: int) : unit =
    let p = Vec2.create (float32 x) (float32 y)
    let evt =
        match kind with
        | 0 -> PointerDown(p, button)
        | 1 -> PointerUp(p, button)
        | 2 -> PointerMove p
        | _ -> PointerLeave p
    page.Input evt |> ignore

[<CompiledName("onWheel")>]
let onWheel (dx: float) (dy: float) : unit = page.Input(Scroll(Vec2.create (float32 dx) (float32 dy))) |> ignore

[<CompiledName("onKey")>]
let onKey (kind: int) : unit =
    let key = Gfx.pendingKey ()
    page.Input(if kind = 0 then KeyDown key else KeyUp key) |> ignore

[<CompiledName("onText")>]
let onText () : unit = page.Input(TextInput(Gfx.pendingKey ())) |> ignore

[<CompiledName("onChord")>]
let onChord () : unit = page.Chord(Gfx.pendingKey ())

[<CompiledName("frame")>]
let frame (nowMs: float) : unit = page.Frame nowMs

// ── what the page's tests read ─────────────────────────────────────────────

/// 1 while somebody is signed in, and which role they have (0 owner, 1 admin, 2 member, 3 viewer; -1 nobody).
[<CompiledName("role")>]
let role () : int =
    match page.App.Model.User with
    | Some u -> (match u.Role with Owner -> 0 | Admin -> 1 | Member -> 2 | Viewer -> 3)
    | None -> -1

/// The page that is on show (0 dashboard, 1 customers, 2 plans, 3 settings).
[<CompiledName("pageNumber")>]
let pageNumber () : int =
    match page.App.Model.Page with
    | Dashboard -> 0
    | CustomersPage -> 1
    | PlansPage -> 2
    | SettingsPage -> 3

/// The failed attempts of the sign-in, and the error on show (0 none, 1 email, 2 password too short, 3 wrong, 4 locked).
[<CompiledName("failures")>]
let failures () : int = page.App.Model.Failures

[<CompiledName("signInError")>]
let signInError () : int =
    match page.App.Model.Error with
    | None -> 0
    | Some EmailInvalid -> 1
    | Some PasswordTooShort -> 2
    | Some WrongCredentials -> 3
    | Some Locked -> 4

/// How many characters the email, the password and the display name hold (a module cannot hand a string to its host).
[<CompiledName("emailLength")>]
let emailLength () : int = page.App.Model.Email.Length

/// Where the caret of the address is, and where its selection started (equal when nothing is selected).
[<CompiledName("emailCaret")>]
let emailCaret () : int = (Model.buf page.App.Model Email).Caret

[<CompiledName("emailAnchor")>]
let emailAnchor () : int = (Model.buf page.App.Model Email).Anchor

[<CompiledName("passwordLength")>]
let passwordLength () : int = page.App.Model.Password.Length

[<CompiledName("displayNameLength")>]
let displayNameLength () : int = page.App.Model.Preferences.Name.Length

/// The customers on show in the data view, and the plan that is bought (0 free, 1 pro, 2 team) and whether it is billed yearly.
[<CompiledName("rowsShown")>]
let rowsShown () : int = page.App.Model.Rows.Length

[<CompiledName("boughtPlan")>]
let boughtPlan () : int = match page.App.Model.Subscription.Plan with Free -> 0 | Pro -> 1 | Team -> 2

[<CompiledName("billedYearly")>]
let billedYearly () : bool = page.App.Model.Subscription.Cadence = Yearly

/// How many customers the workspace has, and how many times the settings were written to the storage.
[<CompiledName("customerCount")>]
let customerCount () : int = page.App.Model.Workspace.Customers.Length

/// How many characters the status bar says.
[<CompiledName("saidLength")>]
let saidLength () : int = page.App.Model.Said.Length

[<CompiledName("settingsWrites")>]
let settingsWrites () : int = page.Writes

[<CompiledName("darkTheme")>]
let darkTheme () : bool = page.App.Model.Preferences.Dark

/// How the rows are sorted: the column (-1: by name) and whether they go up.
[<CompiledName("sortColumn")>]
let sortColumn () : int = match page.App.Model.Sort with Some(c, _) -> c | None -> -1

[<CompiledName("sortUp")>]
let sortUp () : bool = match page.App.Model.Sort with Some(_, up) -> up | None -> true

/// Where the n-th element of a kind is (see `Page.Probe`): the x and the y of its centre, in canvas pixels, -1 when there is no such element.
[<CompiledName("probeX")>]
let probeX (kind: int) (n: int) : float = match page.Probe(kind, n) with Some p -> float p.X | None -> -1.0

[<CompiledName("probeY")>]
let probeY (kind: int) (n: int) : float = match page.Probe(kind, n) with Some p -> float p.Y | None -> -1.0

[<CompiledName("updateMs")>]
let updateMs () : float = page.App.LastUpdateMs
