# fsharp-wasm-saas

<!-- status -->
[![CI](https://github.com/fsharp-wasm/fsharp-wasm-saas/actions/workflows/ci.yml/badge.svg?branch=develop)](https://github.com/fsharp-wasm/fsharp-wasm-saas/actions/workflows/ci.yml) · [Status of every repository](https://fsharp-wasm.github.io/status/)
<!-- /status -->

<!-- platform -->
> **Part of the [fsharp-wasm platform](https://fsharp-wasm.github.io/projects/)**: applications. Builds on [core](https://github.com/fsharp-wasm/fsharp-wasm-core), [graphics](https://github.com/fsharp-wasm/fsharp-wasm-graphics), [runtime](https://github.com/fsharp-wasm/fsharp-wasm-runtime).
> [All projects](https://fsharp-wasm.github.io/projects/) · [Roadmap](https://fsharp-wasm.github.io/docs/roadmap/) · [Tests](https://fsharp-wasm.github.io/tests/) · [Benchmarks](https://fsharp-wasm.github.io/benchmarks/) · [Live demos](https://fsharp-wasm.github.io/demos/)
<!-- /platform -->

A SaaS boilerplate and a runnable demo of it: **sign-in, a workspace in the application shell of [`FSharp.Gui`](https://github.com/fsharp-wasm/fsharp-wasm-gui), a dashboard, a data view of 1 800 customers,
plans with limits and settings**. Written in F# and compiled to WebAssembly GC by [fsharp-wasm](https://github.com/fsharp-wasm/fsharp-wasm); the whole interface is drawn by the module onto one `<canvas>`, and
JavaScript only forwards pointer, wheel, key, text and size events. The product's own code is a library with no widget and no server in it; the demo gives it made-up people and made-up customers.

![The sign-in page, with the four demo accounts](docs/images/saas-signin.png)

![The dashboard: three figures, the monthly recurring revenue, the customers by status](docs/images/saas-dashboard.png)

## What is in it

- **Identity** (`Auth`): a *provider* is a function from credentials to a user or a reason (`Credentials -> Result<User, AuthError>`); the product checks that the address and the password are well formed and that
  attempts remain (five failures and it stops asking), then asks the provider. The page says the same thing for a wrong address and a wrong password, so it does not tell who has an account. The error is a
  live region, so that a screen reader hears it (a sign-out is said politely in the same place), and its place is fixed, so the card does not jump. The status line of the workspace is announced too.
- **Roles** (`Owner`, `Admin`, `Member`, `Viewer`) and the permissions they hold: billing is the owner's, members are the owner's and an admin's, data is edited by all but a viewer. The pages ask `Auth.can`; a control that
  a role may not use is off.
- **Plans** (`Plans`): Free, Pro and Team, priced by the seat in whole cents, a year paid at once with 20 % off, and a move to another plan **refused with the reason** (`TooManySeats`, `TooManyProjects`,
  `TooMuchStorage`) when the workspace uses more than the plan holds.
- **The data view** (`Customers`): a search, a status filter and a sortable grid (`Grid.viewSorted`) over customers made from a seed, with the figures of the dashboard (`Customers.kpis`: monthly recurring
  revenue, active, on trial, churned, churn) computed from the same rows.
- **The shell**: navigation with icons, the header with the person and the role, a status line, a theme (light and dark, in the settings), and on a window narrower than 640 px a drawer in place of the
  sidebar and targets of 44 px.
- **Settings**: the display name (text, umlauts included), the theme, two notification switches, the members of the workspace (their addresses go under their names on a phone).

![The plans: what each one holds and costs, what the workspace uses](docs/images/saas-plans.png)

![The dashboard on a phone: one column, the navigation in a drawer](docs/images/saas-phone-dashboard.png)

## Use it

Sign in with one of the accounts the page offers (press one to fill the form): **Owner**, **Admin**, **Member** or **Viewer**. They are made up and their passwords are printed on the page; a product gives its own
`Auth.Provider` and no list (`Env.Hints` is empty then).

Try: a wrong password (the message and the focus); five wrong passwords (the lock); the **Plans** page as the owner (yearly billing, **Choose Team**; **Choose Free** is refused, because four members and seven projects
do not fit Free) and as an admin (the buttons are off); **Customers**: type in the search, press a status, press a column head to sort, again to reverse, a third time to leave the sort.

## Build and run

No submodules: the platform's libraries are NuGet packages (`FSharp.Wasm.*`, `FSharp.Graphics.*`, `FSharp.Gui`, `Wasmecto`, `FSharpWasmRuntime`, one version for all, `FwVersion` in `Directory.Build.targets`) and the glue of the runtime is the npm package `@fsharp-wasm/runtime`.

```bash
git clone https://github.com/fsharp-wasm/fsharp-wasm-saas.git && cd fsharp-wasm-saas
dotnet run --project tests/Saas.Tests -c Release   # the tests, under .NET
bash build/build.sh                                # compile to WebAssembly GC: dist/SaasApp.wasm (the compiler is the tool of .config/dotnet-tools.json; wasm-tools on the PATH)
npm install                                        # the glue of the runtime and the helper of the end-to-end tests
bash build/serve.sh                                # http://127.0.0.1:8080/web/
node tests/e2e/saas.mjs                            # the module driven in Chromium (SAAS_SHOTS=<dir> writes a screenshot of each page)
```

To try a change of a layer (the core, the scene graph, the GUI layer, the runtime) in this application before it is released: `bash fsharp-wasm-core/tools/fw/feed.sh` packs the checkouts beside it into a local feed, and
`dotnet build -p:FwVersion=<what it printed> -p:RestoreAdditionalProjectSources=<feed>` builds against it.

Measured 2026-12-18: 63 tests under .NET, 38 checks of the compiled module in Chromium, the module 492 141 bytes uncompressed. The checks include that a pass of the update takes under 50 ms; no frame
rate has been measured yet.

| path | what it is |
|---|---|
| `src/Saas` | the product as a library: `Money`, `Auth`, `Plans`, `Customers`, `Model` (the page, the form, the workspace, the update), `View` (the scene), `Demo` (the made-up identity and workspace), `App` |
| `src/Saas.Browser` | the module: the exports that `runtime/gfx.js` calls, and the counts and places the tests read |
| `tests/Saas.Tests` | the product, the model and the scene under .NET (what a click on a place of the resolved scene does) |
| `tests/e2e/saas.mjs`, `tests/e2e/persist.mjs`, `tests/e2e/persist-surreal.mjs` | the compiled module in Chromium: the whole walk from the sign-in to the sign-out, on a desktop and on a phone; what is kept and taken up again after a reload |

## Not yet

- There is **no server**. The identity and the data come in through functions the host gives (`Env`), the demo gives made-up ones. What a person set and bought (the switches, the plan, how it is billed) and what was done to
  the customers are kept in the browser's `localStorage` (2026-12-24, `FSharp.Wasm.Store`: one document for the settings, one record for each changed customer, `Persist.Repository`), so they are there after a reload
  and before anybody signs in; the display name, the sign-in and the demo's seed are not kept, and the data of one browser is not the data of another. The same `Store` is a directory of files under .NET and SurrealDB
  over HTTP (`Surreal.store`): the page keeps its documents in the store that its address asks for (`?store=indexeddb`, or `?store=surreal&surreal=http://host:8000&ns=…&db=…` with a token in `token`),
  and `tests/e2e/persist-surreal.mjs` runs it against SurrealDB in a real browser (the embedded engine of its Node package behind a shim, not a server over the network; the database starts empty). Nothing here runs under
  .NET as a program: the files are tested (a directory is a store), the host that would use them is not built. A real provider answers later than a page can wait: that asks for a host
  that runs commands (`Host` of `FSharp.Gui` has none yet; the page takes the answers of the store through `Dispatch` for now), and the demo's provider answers at once.
- **Sign-up, a forgotten password, two-factor and an invitation** are not built; neither is a payment (a plan is bought by pressing a button).
- The module is a canvas, so what a screen reader reads is the semantic tree (roles, names, values, a live region for the sign-in error), which is built and tested, **not yet put into the page** as an accessible
  DOM beside the canvas.
- A label does not wrap (`FSharp.Gui` has no paragraph widget): the texts are written short. The centre of the donut shows `1800` where the rest of the page says `1,800` (the plot of `FSharp.Graphics` formats it).
- A customer can be added (a name and an email: a trial of Pro that started this month), have its status changed and be removed, by who may edit data. Nothing else of a customer is edited (the plan, the seats, the
  country, the email), and a row is selected and shown, not opened. The changes are kept one record each and read back one after the other, which is for the changes of a workspace made by hand and not for thousands.
- On a phone the customer grid scrolls sideways (its columns are wider than the window); the navigation, the cards and the forms are laid out for the narrow window, the grid is not narrower.

## Contributing

Welcome. [CONTRIBUTING](https://github.com/fsharp-wasm/.github/blob/develop/CONTRIBUTING.md) is the organisation's guide and [AGENTS.md](AGENTS.md) says how the platform is worked on (the compiler comes first: a
fault found here is fixed in the compiler, not worked around here).

- **Run the tests:** `bash build/test.sh` (under .NET); `node tests/e2e/saas.mjs`, `persist.mjs` and `persist-surreal.mjs` for the compiled module in Chromium.
- **A good first contribution:** a permission or a plan limit with a test that states it (`tests/Saas.Tests`); or one of the things above that are not there yet.
- **A change** goes to `develop` as a pull request, with a test that fails without it. Open an issue first for anything larger than a fix.

## License

[Apache-2.0](LICENSE).
