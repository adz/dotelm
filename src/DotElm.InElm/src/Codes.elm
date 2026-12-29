module Codes exposing (hint)

{-| What an error's code adds to what was expected and found.
-}


hint : String -> String
hint code =
    case code of
        "R001" ->
            "Define the name or import it explicitly."

        "R002" ->
            "Expose the member from its defining module, or use its public API."

        "R003" ->
            "Qualify this name with its module."

        "R004" ->
            "Rename or remove the duplicate binding."

        "R005" ->
            "Supply the declared number of type arguments."

        "R006" ->
            "Use a custom type to break the alias cycle."

        "R007" ->
            "Put the annotation immediately before its matching definition."

        "R008" ->
            "Match every constructor argument."

        "R009" ->
            "Add parentheses to choose the grouping."

        "R010" ->
            "Move this declaration to an authorised library."

        "R011" ->
            "Use a supported port shape with a closed serialisable payload."

        "R012" ->
            "Use a record pattern instead."

        "R013" ->
            "Expose the alias name without (..)."

        "R014" ->
            "Use a record for more than three values."

        "R015" ->
            "Remove the type variable, or use it in the alias."

        "R016" ->
            "Give only a type's name or a signature here, with records only as whole arguments. Elm "
                ++ "code goes in an ordinary module beside this one."

        "R017" ->
            "Add the body after the conditions, or define this name as an ordinary Elm function."

        "R018" ->
            "Place needs, requires and ensures before the body of a top-level definition; place invariant "
                ++ "right below the = of its type, which is an alias or an opaque custom type."

        "R019" ->
            "Use result only inside ensures, not in requires."

        "R020" ->
            "Keep what dotelm bind writes unexposed; expose your own module, such as a record of "
                ++ "functions a test can replace."

        "R021" ->
            "Put it in a custom type of your own whose constructor is not exposed."

        "R022" ->
            "Name the type in one import, and write the other with its module's name. See language.md "
                ++ "for a warning instead."

        "T001" ->
            "Change this expression to match the expected type."

        "T002" ->
            "Break the self-application or use a custom recursive type."

        "T003" ->
            "Add the field or correct its name."

        "T004" ->
            "Use a smaller whole number, or a Float."

        "T005" ->
            "Turn this value into a String with a function of your own."

        "T007" ->
            "Use a type whose module has andThen, or say the type of the definition."

        "T006" ->
            "Write a value of this type for the _."

        "E001" ->
            "Add the effect to the line that begins with needs."

        "E002" ->
            "Remove the effect from the line that begins with needs."

        "L001" ->
            "Add the signature above the definition, or let dotelm check --fix do it."

        "L002" ->
            "Add the line that begins with needs, or let dotelm check --fix do it."

        "C001" ->
            "Add a branch for the missing pattern."

        "C002" ->
            "Remove this branch or make its pattern more specific."

        "G001" ->
            "Remove an import to break the module cycle."

        "G002" ->
            "Delay the recursive reference inside a function."

        "G003" ->
            "Rename the module, or move its file."

        "D001" ->
            "Look at what derive of this module takes, or remove the module from the line."

        "K001" ->
            "Add a reviewed signature for this authorised kernel reference."

        "K002" ->
            "Correct what the package says of itself: its signatures or its elm.json."

        _ ->
            ""
