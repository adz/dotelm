namespace DotElm.Programs

/// The settings and environment names that the host read once, so no other part reads the environment.
type Surroundings = {
    /// The path override for the z3 solver, from DOTELM_Z3. None when it is unset or empty.
    Z3: string option
    /// The path override for elm-format, from DOTELM_FORMATTER. None when it is unset or empty.
    Formatter: string option
    /// The executable override for the compiled replay check host, from DOTELM_CHECKS_HOST. None when unset or empty.
    ChecksHost: string option
    /// The environment variables a child process may inherit, with their values: only the names that running a program needs.
    ForChildren: (string * string) list
    /// Every environment variable name this process saw. A child is started with none of them, then given its allowed ones.
    Names: string list
}

module Surroundings =
    /// The only environment variable names that a child process may inherit.
    let private childNames = set [ "PATH"; "HOME"; "DOTNET_ROOT"; "DOTNET_ROOT_X64"; "SystemRoot"; "TEMP"; "TMP" ]

    /// Makes the record from raw environment variable pairs. An empty value counts as absent.
    let ofPairs (pairs: (string * string) list) : Surroundings =
        let find name =
            pairs
            |> List.tryFind (fun (found, _) -> found = name)
            |> Option.bind (fun (_, value) -> if System.String.IsNullOrEmpty value then None else Some value)
        {
            Z3 = find "DOTELM_Z3"
            Formatter = find "DOTELM_FORMATTER"
            ChecksHost = find "DOTELM_CHECKS_HOST"
            ForChildren = pairs |> List.filter (fun (name, _) -> Set.contains name childNames)
            Names = pairs |> List.map fst
        }
