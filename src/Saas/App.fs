namespace Saas

open FSharp.Math
open FSharp.Graphics.Core
open FSharp.Graphics.Scene
open FSharp.Gui

/// The product as a program for a host: the host gives the identity and the workspace (`Env`), the window's own messages are `Gui`, and a window of another size is told to the model.
module App =

    let theme (size: Vec2) (m: Model) : Theme =
        let t = if m.Preferences.Dark then Theme.dark else Theme.light
        if Shell.isCompact size then Theme.touch t else t

    let program (env: Env) : Program<Model, Msg> =
        { Update = Model.update env
          Lift = Gui
          Unlift = (function Gui u -> Some u | _ -> None)
          Focus = Model.focusRequest
          Theme = theme
          Fit = (fun size m -> if size.X = m.Window.X && size.Y = m.Window.Y then None else Some(Fit size))
          View = fun ui size m -> View.view ui env m size }

    /// A host that runs the product on a canvas.
    let start (text: ITextEngine) (env: Env) (clock: unit -> float) : Host<Model, Msg> = Host(text, program env, Model.init env.Workspace, clock)
