namespace Termacy.Elm.Compiler

open System.Text

module Parser =
    let parseModule source : Result<Module, Error list> =
        let tokens, comments = Lexer.scan source
        let mutable index = 0
        let mutable depth = 0
        let current () = tokens[index]
        let text () = (current ()).Text
        let is value = text () = value
        let peek n = tokens[min (tokens.Length - 1) (index + n)]
        let ended () = (current ()).Kind = Lexer.Kind.End
        let problem expected hint =
            match (current ()).Error with
            | Some error -> raise (Lexer.InvalidSyntax error)
            | None -> Lexer.fail (current ()).Range expected (if ended () then "end of input" else $"'{text ()}'") hint
        let take () =
            match (current ()).Error with
            | Some error -> raise (Lexer.InvalidSyntax error)
            | None -> ()
            if ended () then problem "syntax" "Complete the declaration."
            let token = current ()
            index <- index + 1
            token
        let skip value =
            if not (is value) then problem value $"Insert {value} here."
            take () |> ignore
        let located start value =
            { Value = value; Range = { Start = start; End = tokens[max 0 (index - 1)].Range.End } }
        let identifier () =
            let token = take ()
            { Value = token.Text; Range = token.Range }
        let keywords = set ["module"; "port"; "effect"; "where"; "exposing"; "import"; "as"; "type"; "alias"; "infix"; "if"; "then"; "else"; "let"; "in"; "case"; "of"]
        let lower () = (current ()).Kind = Lexer.Kind.LowerName && not (Set.contains (text ()) keywords)
        let upper () = (current ()).Kind = Lexer.Kind.UpperName
        let name capital =
            if not (if capital then upper () else lower ()) then problem (if capital then "uppercase name" else "lowercase name") "Use an Elm identifier with the expected casing."
            identifier ()
        let enter () =
            depth <- depth + 1
            if depth > 128 then problem "nesting at most 128 levels" "Split the expression into smaller definitions."
        let leave result = depth <- depth - 1; result
        let boundary baseline start stops =
            ended () || Set.contains (text ()) stops || ((current ()).Range.Start.Line > start && (current ()).Range.Start.Column <= baseline)
        let indented baseline =
            if index > 0 && (current ()).Range.Start.Line > tokens[index - 1].Range.End.Line && (current ()).Range.Start.Column <= baseline then
                problem "indented continuation" "Indent this line beyond its enclosing declaration."
        let adjacent () = index > 0 && (current ()).Range.Start.Offset = tokens[index - 1].Range.End.Offset
        let qualified capitalOnly =
            let start = (current ()).Range.Start
            let names = ResizeArray<string>()
            let mutable capital = upper ()
            names.Add((name capital).Value)
            let mutable more = capital
            while more && is "." && adjacent () && (peek 1).Range.Start.Offset = (current ()).Range.End.Offset do
                skip "."
                capital <- upper ()
                if capitalOnly && not capital then problem "uppercase module name" "Capitalize each segment of a module name."
                names.Add((name capital).Value)
                more <- capital
            located start (List.ofSeq names)
        let operator () =
            (current ()).Kind = Lexer.Kind.Operator && not (Set.contains (text ()) (set ["="; ":"; "->"; "|"; "."; ".."]))
        let exposing () =
            let start = (current ()).Range.Start
            skip "exposing"
            skip "("
            let value =
                if is ".." then skip ".."; ExposeAll
                else
                    let items = ResizeArray<Located<Exposed>>()
                    let item () =
                        let start = (current ()).Range.Start
                        let value =
                            if is "(" then
                                skip "("
                                if not (operator ()) then problem "operator" "Put an operator in parentheses."
                                let op = identifier ()
                                skip ")"
                                ExposedOperator op
                            elif upper () then
                                let id = name true
                                let constructors = is "("
                                if constructors then skip "("; skip ".."; skip ")"
                                ExposedType (id, constructors)
                            else ExposedValue (name false)
                        located start value
                    items.Add(item ())
                    while is "," do skip ","; items.Add(item ())
                    Explicit (List.ofSeq items)
            skip ")"
            located start value
        let rec typeExpression baseline stops =
            enter ()
            indented baseline
            let start = (current ()).Range.Start
            let first = typeAtom baseline
            let arguments = ResizeArray<Located<TypeSyntax>>()
            while not (boundary baseline start.Line stops) && (lower () || upper () || is "(" || is "{") do arguments.Add(typeAtom baseline)
            let applied = if arguments.Count = 0 then first else located start (TypeApplication (first, List.ofSeq arguments))
            let result =
                if is "->" && not (Set.contains "->" stops) then
                    skip "->"
                    located start (FunctionType (applied, typeExpression baseline stops))
                else applied
            leave result
        and typeAtom baseline =
            let start = (current ()).Range.Start
            if lower () then located start (TypeVariable (name false))
            elif upper () then located start (TypeName (qualified false))
            elif is "(" then
                skip "("
                let items = ResizeArray<Located<TypeSyntax>>()
                if not (is ")") then
                    items.Add(typeExpression baseline (set [","; ")"]))
                    while is "," do skip ","; items.Add(typeExpression baseline (set [","; ")"]))
                skip ")"
                match List.ofSeq items with
                | [] -> located start UnitType
                | [item] -> { item with Range = (located start ()).Range }
                | values -> located start (TupleType values)
            elif is "{" then
                skip "{"
                let extension =
                    if lower () && (peek 1).Text = "|" then
                        let id = name false
                        skip "|"
                        Some id
                    else None
                let fields = ResizeArray<Located<TypeField>>()
                if not (is "}") then
                    fields.Add(typeField baseline)
                    while is "," do skip ","; fields.Add(typeField baseline)
                skip "}"
                located start (RecordType (extension, List.ofSeq fields))
            else problem "type" "Use a type name, tuple or record type."
        and typeField baseline : Located<TypeField> =
            let start = (current ()).Range.Start
            let id = name false
            skip ":"
            let fieldType = typeExpression baseline (set [","; "}"])
            located start { Name = id; Type = fieldType }
        and pattern baseline stops =
            enter ()
            let start = (current ()).Range.Start
            let first = patternAtom baseline
            let mutable result =
                match first.Value with
                | ConstructorPattern (id, []) ->
                    let arguments = ResizeArray<Located<Pattern>>()
                    while not (boundary baseline start.Line stops) && patternStart () do arguments.Add(patternAtom baseline)
                    located start (ConstructorPattern (id, List.ofSeq arguments))
                | _ -> first
            if is "::" && not (Set.contains "::" stops) then
                skip "::"
                result <- located start (ConsPattern (result, pattern baseline (Set.add "as" stops)))
            if is "as" && not (Set.contains "as" stops) then
                skip "as"
                result <- located start (AliasPattern (result, name false))
            leave result
        and patternStart () =
            lower () || upper () || List.contains (current ()).Kind [Lexer.Kind.Wildcard; Lexer.Kind.Number; Lexer.Kind.String; Lexer.Kind.Character] || List.contains (text ()) ["("; "["; "{"; "-"]
        and patternAtom baseline =
            let start = (current ()).Range.Start
            let value =
                if lower () then VariablePattern (name false)
                elif upper () then ConstructorPattern (qualified false, [])
                elif (current ()).Kind = Lexer.Kind.Wildcard then take () |> ignore; WildcardPattern
                elif (current ()).Kind = Lexer.Kind.Number then
                    let token = take ()
                    match Lexer.number token.Text with
                    | Integer value -> NumberPattern (Integer value)
                    | FloatingPoint _ -> Lexer.fail token.Range "integer pattern" $"'{token.Text}'" "Only integer numbers are allowed in patterns."
                elif (current ()).Kind = Lexer.Kind.String then StringPattern (Lexer.literal (take ()).Text)
                elif (current ()).Kind = Lexer.Kind.Character then CharacterPattern (Rune.GetRuneAt(Lexer.literal (take ()).Text, 0))
                elif is "-" then
                    skip "-"
                    if (current ()).Kind <> Lexer.Kind.Number then problem "number" "Use a numeric literal after minus in a pattern."
                    let token = take ()
                    match Lexer.number token.Text with
                    | Integer n -> NumberPattern (Integer -n)
                    | FloatingPoint _ -> Lexer.fail token.Range "integer pattern" $"'{token.Text}'" "Only integer numbers are allowed in patterns."
                elif is "(" || is "[" then
                    let list = is "["
                    let close = if list then "]" else ")"
                    take () |> ignore
                    let items = ResizeArray<Located<Pattern>>()
                    if not (is close) then
                        items.Add(pattern baseline (set [","; close]))
                        while is "," do skip ","; items.Add(pattern baseline (set [","; close]))
                    skip close
                    match list, List.ofSeq items with
                    | true, values -> ListPattern values
                    | false, [] -> UnitPattern
                    | false, [item] -> item.Value
                    | false, values -> TuplePattern values
                elif is "{" then
                    skip "{"
                    let names = ResizeArray<Identifier>()
                    names.Add(name false)
                    while is "," do skip ","; names.Add(name false)
                    skip "}"
                    RecordPattern (List.ofSeq names)
                else problem "pattern" "Use a name, literal, constructor, tuple, list or record pattern."
            located start value
        and expression baseline stops =
            enter ()
            indented baseline
            let start = (current ()).Range.Start
            if boundary baseline start.Line stops then problem "expression" "Add an expression indented beyond its declaration."
            let first = application baseline stops
            let chain = ResizeArray<Identifier * Located<Expression>>()
            while not (boundary baseline start.Line stops) && operator () do
                let op = identifier ()
                chain.Add(op, application baseline stops)
            if is "=" then problem "operator such as ==" "Use == for equality; = only introduces a definition."
            let result = if chain.Count = 0 then first else located start (OperatorChain (first, List.ofSeq chain))
            leave result
        and atomStart () =
            lower () || upper () || List.contains (current ()).Kind [Lexer.Kind.Number; Lexer.Kind.String; Lexer.Kind.Character] || List.contains (text ()) ["("; "["; "{"; "."]
        and application baseline stops =
            let start = (current ()).Range.Start
            let first = term baseline stops
            let arguments = ResizeArray<Located<Expression>>()
            let mutable more = true
            while more && not (boundary baseline start.Line stops) do
                let negativeArgument = is "-" && not (adjacent ()) && (peek 1).Range.Start.Offset = (current ()).Range.End.Offset
                if atomStart () || negativeArgument then arguments.Add(term baseline stops)
                else more <- false
            if arguments.Count = 0 then first else located start (Application (first, List.ofSeq arguments))
        and term baseline stops =
            enter ()
            indented baseline
            let start = (current ()).Range.Start
            let value =
                if is "if" then
                    skip "if"
                    let condition = expression baseline (Set.add "then" stops)
                    skip "then"
                    let yes = expression baseline (Set.add "else" stops)
                    skip "else"
                    IfExpression (condition, yes, expression baseline stops)
                elif is "\\" then
                    skip "\\"
                    let arguments = ResizeArray<Located<Pattern>>()
                    arguments.Add(patternAtom baseline)
                    while not (is "->") && patternStart () && not (boundary baseline start.Line stops) do arguments.Add(patternAtom baseline)
                    skip "->"
                    Lambda (List.ofSeq arguments, expression baseline stops)
                elif is "let" then letExpression baseline stops
                elif is "case" then caseExpression baseline stops
                elif is "-" then skip "-"; Negation (term baseline stops)
                elif lower () || upper () then Reference (qualified false)
                elif (current ()).Kind = Lexer.Kind.Number then NumberLiteral (Lexer.number (take ()).Text)
                elif (current ()).Kind = Lexer.Kind.String then StringLiteral (Lexer.literal (take ()).Text)
                elif (current ()).Kind = Lexer.Kind.Character then CharacterLiteral (Rune.GetRuneAt(Lexer.literal (take ()).Text, 0))
                elif is "." then skip "."; Accessor (name false)
                elif is "(" || is "[" then
                    let list = is "["
                    let close = if list then "]" else ")"
                    take () |> ignore
                    if not list && operator () && (peek 1).Text = ")" then
                        let op = identifier ()
                        skip ")"
                        OperatorFunction op
                    else
                        let items = ResizeArray<Located<Expression>>()
                        if not (is close) then
                            items.Add(expression baseline (set [","; close]))
                            while is "," do skip ","; items.Add(expression baseline (set [","; close]))
                        skip close
                        match list, List.ofSeq items with
                        | true, values -> ListExpression values
                        | false, [] -> UnitExpression
                        | false, [item] -> item.Value
                        | false, values -> TupleExpression values
                elif is "{" then recordExpression baseline
                else problem "expression" "Add a literal, name or compound expression."
            let mutable result = located start value
            while is "." && adjacent () do
                skip "."
                result <- located start (FieldAccess (result, name false))
            leave result
        and recordExpression baseline =
            skip "{"
            let extension =
                if lower () && (peek 1).Text = "|" then
                    let id = name false
                    skip "|"
                    Some id
                else None
            let fields = ResizeArray<Located<RecordField>>()
            if not (is "}") then
                fields.Add(recordField baseline)
                while is "," do skip ","; fields.Add(recordField baseline)
            skip "}"
            match extension with
            | None -> RecordExpression (List.ofSeq fields)
            | Some id -> RecordUpdate (id, List.ofSeq fields)
        and recordField baseline : Located<RecordField> =
            let start = (current ()).Range.Start
            let id = name false
            skip "="
            let value = expression baseline (set [","; "}"])
            located start { Name = id; Expression = value }
        and letExpression baseline stops =
            skip "let"
            let indent = (current ()).Range.Start.Column
            if indent <= baseline then problem "indented let declaration" "Indent declarations beyond the enclosing definition."
            let declarations = ResizeArray<Located<Declaration>>()
            declarations.Add(valueDeclaration indent)
            while not (is "in") && not (ended ()) && (current ()).Range.Start.Column = indent do declarations.Add(valueDeclaration indent)
            skip "in"
            LetExpression (List.ofSeq declarations, expression baseline stops)
        and caseExpression baseline stops =
            skip "case"
            let subject = expression baseline (Set.add "of" stops)
            skip "of"
            let indent = (current ()).Range.Start.Column
            if indent <= baseline then problem "indented case branch" "Indent branches beyond the enclosing definition."
            let branches = ResizeArray<Located<CaseBranch>>()
            branches.Add(branch indent stops)
            while not (ended ()) && not (Set.contains (text ()) stops) && (current ()).Range.Start.Column = indent do branches.Add(branch indent stops)
            CaseExpression (subject, List.ofSeq branches)
        and branch indent stops : Located<CaseBranch> =
            let start = (current ()).Range.Start
            let pat = pattern indent (Set.add "->" stops)
            skip "->"
            let body = expression indent stops
            located start { Pattern = pat; Body = body }
        and valueDeclaration indent =
            let start = (current ()).Range.Start
            let named = lower ()
            let head =
                if named then Named (name false, [])
                else Destructuring (pattern indent (set ["="]))
            let value =
                match head with
                | Named (id, _) when is ":" ->
                    skip ":"
                    TypeAnnotation (id, typeExpression indent Set.empty)
                | _ ->
                    let head =
                        match head with
                        | Named (id, _) ->
                            let arguments = ResizeArray<Located<Pattern>>()
                            while not (is "=") && patternStart () && not (boundary indent start.Line Set.empty) do arguments.Add(patternAtom indent)
                            Named (id, List.ofSeq arguments)
                        | Destructuring _ -> head
                    skip "="
                    ValueDeclaration (head, expression indent (set ["in"]))
            located start value
        let header () =
            let start = (current ()).Range.Start
            let effect = is "effect"
            let port = is "port"
            if effect || port then take () |> ignore
            skip "module"
            if not (upper ()) then problem "module name" "Use an uppercase module name."
            let moduleName = qualified true
            let kind =
                if effect then
                    skip "where"
                    skip "{"
                    let entry () : Located<ManagerEntry> =
                        let start = (current ()).Range.Start
                        let id = name false
                        skip "="
                        let managerType = name true
                        located start { Name = id; Type = managerType }
                    let entries = ResizeArray<Located<ManagerEntry>>()
                    entries.Add(entry ())
                    while is "," do skip ","; entries.Add(entry ())
                    skip "}"
                    Effect (List.ofSeq entries)
                elif port then Port else Ordinary
            let exports = exposing ()
            located start { Kind = kind; Name = moduleName; Exposing = exports }
        let importDeclaration () =
            let start = (current ()).Range.Start
            skip "import"
            if not (upper ()) then problem "module name" "Use an uppercase module name."
            let moduleName = qualified true
            let alias = if is "as" then skip "as"; Some (name true) else None
            let exports = if is "exposing" then Some (exposing ()) else None
            located start { Name = moduleName; Alias = alias; Exposing = exports }
        let typeDeclaration () =
            let start = (current ()).Range.Start
            skip "type"
            let alias = is "alias"
            if alias then skip "alias"
            let id = name true
            let variables = ResizeArray<Identifier>()
            while lower () do variables.Add(name false)
            skip "="
            let value =
                if alias then TypeAlias (id, List.ofSeq variables, typeExpression 1 Set.empty)
                else
                    let constructor () : Located<Constructor> =
                        let start = (current ()).Range.Start
                        let id = name true
                        let arguments = ResizeArray<Located<TypeSyntax>>()
                        while not (ended ()) && (current ()).Range.Start.Column > 1 && (lower () || upper () || is "(" || is "{") do arguments.Add(typeAtom 1)
                        located start { Name = id; Arguments = List.ofSeq arguments }
                    let constructors = ResizeArray<Located<Constructor>>()
                    constructors.Add(constructor ())
                    while is "|" do skip "|"; constructors.Add(constructor ())
                    CustomType (id, List.ofSeq variables, List.ofSeq constructors)
            located start value
        let infixDeclaration () =
            let start = (current ()).Range.Start
            skip "infix"
            let associativity =
                match text () with
                | "left" -> take () |> ignore; Left
                | "right" -> take () |> ignore; Right
                | "non" -> take () |> ignore; Non
                | _ -> problem "left, right or non" "Choose an operator associativity."
            if (current ()).Kind <> Lexer.Kind.Number || (text ()).Length <> 1 then problem "precedence from 0 to 9" "Use a single digit."
            let precedence = int (take ()).Text
            skip "("
            if not (operator ()) then problem "operator" "Put an operator symbol in parentheses."
            let op = identifier ()
            skip ")"
            skip "="
            let functionName = name false
            located start (InfixDeclaration (associativity, precedence, op, functionName))
        let errors = ResizeArray<Error>()
        let declarations = ResizeArray<Located<Declaration>>()
        let imports = ResizeArray<Located<Import>>()
        let mutable moduleHeader = None
        let recover startIndex (error: Error) =
            // Do not mistake an unindented branch, or a damaged let's bindings,
            // for fresh declarations. Unclosed brackets must not hide later ones.
            depth <- 0
            let mutable lets =
                if error.Expected = "indented let declaration" then
                    tokens[startIndex .. index - 1] |> Array.sumBy (fun token -> if token.Text = "let" then 1 elif token.Text = "in" then -1 else 0)
                else 0
            if index <= startIndex && not (ended ()) then index <- index + 1
            let mutable found = false
            while not (ended ()) && not found do
                let fresh = (current ()).Range.Start.Line > tokens[startIndex].Range.Start.Line && (current ()).Range.Start.Column = 1
                let mutable cursor = index
                let mutable arrow = false
                let mutable definition = false
                while cursor < tokens.Length && tokens[cursor].Range.Start.Line = (current ()).Range.Start.Line && not definition do
                    if tokens[cursor].Text = "->" then arrow <- true
                    if tokens[cursor].Text = "=" || tokens[cursor].Text = ":" then definition <- true
                    cursor <- cursor + 1
                let candidate = (lower () && not arrow) || ((upper () || is "(" || is "{") && definition && not arrow) || List.contains (text ()) ["type"; "port"; "infix"; "import"]
                found <- fresh && lets = 0 && candidate
                if not found then
                    if is "in" then lets <- max 0 (lets - 1)
                    elif is "let" && lets > 0 then lets <- lets + 1
                    index <- index + 1
        let attempt action =
            let startIndex = index
            try action ()
            with Lexer.InvalidSyntax error -> errors.Add error; recover startIndex error
        attempt (fun () ->
            if (current ()).Range.Start.Column <> 1 then problem "module header in column 1" "Remove indentation before the module header."
            moduleHeader <- Some (header ()))
        let mutable allowImports = true
        while not (ended ()) do
            attempt (fun () ->
                if (current ()).Range.Start.Column <> 1 then problem "declaration in column 1" "Align top-level declarations at column 1; indent continuation lines."
                if is "import" && allowImports then imports.Add(importDeclaration ())
                else
                    allowImports <- false
                    let declaration =
                        if is "type" then typeDeclaration ()
                        elif is "infix" then infixDeclaration ()
                        elif is "port" then
                            let start = (current ()).Range.Start
                            skip "port"
                            let id = name false
                            skip ":"
                            located start (PortDeclaration (id, typeExpression 1 Set.empty))
                        else valueDeclaration 1
                    declarations.Add declaration)
        match List.ofSeq errors, moduleHeader with
        | [], Some moduleHeader ->
            Ok { Range = { Start = moduleHeader.Range.Start; End = (current ()).Range.End }; Header = moduleHeader; Imports = List.ofSeq imports; Declarations = List.ofSeq declarations; Comments = comments }
        | errors, _ -> Error errors
