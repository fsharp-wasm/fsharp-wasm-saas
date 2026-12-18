namespace Saas

type PlanId =
    | Free
    | Pro
    | Team

type Cadence =
    | Monthly
    | Yearly

/// An amount of what a plan limits: the limit of a plan, or what a workspace uses.
type Quota = { Seats: int; Projects: int; StorageGb: int }

type Plan =
    { Id: PlanId
      Name: string
      /// what one seat costs in a month, in cents
      SeatCents: int64
      Limits: Quota
      /// what the plan has besides its limits
      Extras: string list }

/// What a workspace has bought.
type Subscription = { Plan: PlanId; Cadence: Cadence }

/// A limit that a move to another plan would break.
type Blocker =
    | TooManySeats of used: int * limit: int
    | TooManyProjects of used: int * limit: int
    | TooMuchStorage of used: int * limit: int

/// The plans, what they cost, and whether a workspace may move from one to another.  Prices are whole cents and are billed by the seat; a year is paid at once at a discount.
module Plans =

    let all : Plan list =
        [ { Id = Free; Name = "Free"; SeatCents = 0L; Limits = { Seats = 3; Projects = 3; StorageGb = 1 }; Extras = [ "Community support" ] }
          { Id = Pro; Name = "Pro"; SeatCents = 1200L; Limits = { Seats = 10; Projects = 50; StorageGb = 100 }; Extras = [ "Email support"; "Export to CSV" ] }
          { Id = Team; Name = "Team"; SeatCents = 2900L; Limits = { Seats = 100; Projects = 500; StorageGb = 1000 }; Extras = [ "Priority support"; "Audit log"; "Single sign-on" ] } ]

    let find (id: PlanId) : Plan = all |> List.find (fun p -> p.Id = id)

    /// What a year costs less than twelve months, in percent.
    let yearlyDiscountPercent : int64 = 20L

    /// What the workspace pays for one billing period: a month, or a year (twelve months less the discount, rounded to the cent).
    let price (plan: Plan) (cadence: Cadence) (seats: int) : int64 =
        let month = plan.SeatCents * int64 seats
        match cadence with
        | Monthly -> month
        | Yearly -> (month * 12L * (100L - yearlyDiscountPercent) + 50L) / 100L

    /// The same per month, for plans of different cadences to be compared.
    let perMonth (plan: Plan) (cadence: Cadence) (seats: int) : int64 =
        match cadence with
        | Monthly -> price plan Monthly seats
        | Yearly -> (price plan Yearly seats + 6L) / 12L

    /// What a year pays less than twelve months of the same plan.
    let saving (plan: Plan) (seats: int) : int64 = price plan Monthly seats * 12L - price plan Yearly seats

    let private storage (gb: int) : string = if gb >= 1000 && gb % 1000 = 0 then string (gb / 1000) + " TB" else string gb + " GB"

    /// What a plan offers, in words: its limits and then what it has besides.
    let features (plan: Plan) : string list =
        [ "Up to " + string plan.Limits.Seats + " members"
          string plan.Limits.Projects + " projects"
          storage plan.Limits.StorageGb + " storage" ]
        @ plan.Extras

    /// What of the workspace's use is more than the plan allows.
    let blockers (used: Quota) (plan: Plan) : Blocker list =
        [ if used.Seats > plan.Limits.Seats then TooManySeats(used.Seats, plan.Limits.Seats)
          if used.Projects > plan.Limits.Projects then TooManyProjects(used.Projects, plan.Limits.Projects)
          if used.StorageGb > plan.Limits.StorageGb then TooMuchStorage(used.StorageGb, plan.Limits.StorageGb) ]

    let blockerText (b: Blocker) : string =
        match b with
        | TooManySeats(used, limit) -> string used + " members, the plan has " + string limit
        | TooManyProjects(used, limit) -> string used + " projects, the plan has " + string limit
        | TooMuchStorage(used, limit) -> string used + " GB used, the plan has " + string limit

    /// The subscription after a move to `target` at `cadence`, or what stands in the way.
    let change (used: Quota) (target: PlanId) (cadence: Cadence) : Result<Subscription, Blocker list> =
        match blockers used (find target) with
        | [] -> Ok { Plan = target; Cadence = cadence }
        | bs -> Error bs
