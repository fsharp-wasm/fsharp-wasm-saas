namespace Saas

/// What a person may do in a workspace, by the role they have in it.
type Role =
    | Owner
    | Admin
    | Member
    | Viewer

type Permission =
    | ManageBilling
    | ManageMembers
    | EditData
    | ReadData

/// Who is signed in.
type User = { Id: string; Name: string; Email: string; Role: Role }

type Credentials = { Email: string; Password: string }

type AuthError =
    | EmailInvalid
    | PasswordTooShort
    | WrongCredentials
    | Locked

/// Identity.  The product does not check passwords itself: the host gives it a `Provider` (a call to a server, a library, the demo's table) and the product asks it for credentials that are well
/// formed and while attempts remain.  What a provider answers is a value (`Result`), so that the page shows it and the tests state it; a real one answers later than the page can wait, which
/// asks for a host that runs commands (see the README: `Host` has none yet).
module Auth =

    let minPassword : int = 8

    /// The attempts that fail before the page stops asking (a server has its own limit and the last word; this one spares it the calls).
    let maxAttempts : int = 5

    type Provider = Credentials -> Result<User, AuthError>

    let roleName (r: Role) : string =
        match r with
        | Owner -> "Owner"
        | Admin -> "Admin"
        | Member -> "Member"
        | Viewer -> "Viewer"

    let can (role: Role) (p: Permission) : bool =
        match p, role with
        | ReadData, _ -> true
        | EditData, (Owner | Admin | Member) -> true
        | ManageMembers, (Owner | Admin) -> true
        | ManageBilling, Owner -> true
        | _ -> false

    /// One at-sign with something before it, and a domain with a dot that is neither its first nor its last character; no blanks.  What a mailbox accepts is for the mail server to say.
    let validEmail (email: string) : bool =
        let at = email.IndexOf '@'
        let domain = if at < 0 then "" else email.Substring(at + 1)
        let dot = domain.LastIndexOf '.'
        email.Length <= 254 && at > 0 && at = email.LastIndexOf '@' && email.IndexOf ' ' < 0 && dot > 0 && dot < domain.Length - 1

    /// The address as it is compared: without the blanks around it, in lower case.
    let normalize (email: string) : string = email.Trim().ToLowerInvariant()

    let validate (c: Credentials) : AuthError option =
        if not (validEmail (normalize c.Email)) then Some EmailInvalid
        elif c.Password.Length < minPassword then Some PasswordTooShort
        else None

    /// Asks the provider, if the credentials are well formed and the page has not given up: `failures` is how many attempts have failed.
    let signIn (provider: Provider) (failures: int) (c: Credentials) : Result<User, AuthError> =
        if failures >= maxAttempts then Error Locked
        else
            match validate c with
            | Some e -> Error e
            | None -> provider { c with Email = normalize c.Email }

    /// What the page says: the same words for a wrong email and a wrong password, so that it does not tell who has an account.
    let message (e: AuthError) : string =
        match e with
        | EmailInvalid -> "Enter an email address like name@company.com."
        | PasswordTooShort -> "A password has at least " + string minPassword + " characters."
        | WrongCredentials -> "The email or the password is wrong."
        | Locked -> "Too many attempts. Try again later."
