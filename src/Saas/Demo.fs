namespace Saas

/// The identity of the demo: four made-up accounts, one for each role.  The page lists them, because a demo that nobody can sign in to shows nothing; a product gives its own `Auth.Provider`
/// and no list.  The passwords are not secrets: they are printed on the sign-in page.
module Demo =

    let private account (id: string) (name: string) (email: string) (role: Role) (password: string) : User * string =
        { Id = id; Name = name; Email = email; Role = role }, password

    let private table : (User * string) list =
        [ account "u1" "Mara Lindqvist" "mara@northwind.example" Owner "owner-demo"
          account "u2" "Jonas Keller" "jonas@northwind.example" Admin "admin-demo"
          account "u3" "Priya Nair" "priya@northwind.example" Member "member-demo"
          account "u4" "Tom Okafor" "tom@northwind.example" Viewer "viewer-demo" ]

    /// The people of the workspace: the demo's accounts.
    let users : User list = table |> List.map fst

    /// The credentials that the sign-in page offers.
    let credentials : Credentials list = table |> List.map (fun (u, p) -> { Email = u.Email; Password = p })

    let provider : Auth.Provider =
        fun c ->
            match table |> List.tryFind (fun (u, p) -> u.Email = c.Email && p = c.Password) with
            | Some(u, _) -> Ok u
            | None -> Error WrongCredentials

    /// The workspace of the demo: four people, what they use (a Free plan would not hold it), a Pro subscription billed monthly, and 1,800 customers made from a seed.
    let workspace : Workspace =
        { Name = "Northwind Traders"
          Members = users
          Used = { Seats = users.Length; Projects = 7; StorageGb = 12 }
          Subscription = { Plan = Pro; Cadence = Monthly }
          Customers = Customers.make 1800 11u }

    let env : Env = { Provider = provider; Hints = credentials; Download = (fun _ _ -> ()); Copy = ignore; Paste = ignore; Workspace = workspace }
