namespace DotElm.Programs

/// The settings and environment names that the host read once, so no other part reads the environment.
type Surroundings = {
    /// The path override for the z3 solver, from DOTELM_Z3. None when it is unset or empty.
    Z3: string option
    /// The path override for elm-format, from DOTELM_FORMATTER. None when it is unset or empty.
    Formatter: string option
    /// The executable override for the compiled replay check host, from DOTELM_CHECKS_HOST. None when unset or empty.
    ChecksHost: string option
    /// The variables a child process may inherit, with their values: only those that running a program needs.
    ForChildren: (string * string) list
    /// The settings of the user's program: the variables that begin with SETTING_, without that beginning.
    ForSettings: (string * string) list
    /// The name of every variable of this process. A child starts with none of them, and gets those it may have.
    Names: string list
}

module Surroundings =
    /// The only environment variable names that a child process may inherit.
    let private childNames = set [ "PATH"; "HOME"; "DOTNET_ROOT"; "DOTNET_ROOT_X64"; "SystemRoot"; "TEMP"; "TMP" ]

    let private settings = "SETTING_"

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
            ForSettings =
                pairs
                |> List.filter (fun (name, _) -> name.StartsWith(settings, System.StringComparison.Ordinal))
                |> List.map (fun (name, value) -> name.Substring settings.Length, value)
            Names = pairs |> List.map fst
        }
