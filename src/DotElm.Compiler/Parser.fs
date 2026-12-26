namespace DotElm.Compiler

open System.Text

module Parser =
    // Built once. Parsing asks about these for almost every word.
    let private keywords =
        System.Collections.Generic.HashSet<string>(
            [
                "module"
                "port"
                "where"
                "exposing"
                "import"
                "as"
                "type"
                "if"
                "then"
                "else"
                "let"
                "in"
                "case"
                "of"
            ]
        )
    let private isAssociativity word = word = "left" || word = "right" || word = "non"
    let private reserved = System.Collections.Generic.HashSet<string>([ "="; ":"; "->"; "|"; "."; ".." ])
    let private commaOrRound = set [ ","; ")" ]
    let private commaOrSquare = set [ ","; "]" ]
    let private commaOrCurly = set [ ","; "}" ]
    let private equals = set [ "=" ]
    let private inWord = set [ "in" ]

    // Recursive descent must fit on the host stack even for malicious or accidentally deep input.
    let private maximumNesting = 128

    type private Parsing(source) =
        let tokens, comments = Lexer.scan source
        let mutable index = 0
        let mutable depth = 0
        let current () = tokens[index]
        let text () = (current ()).Text
        let is value = text () = value
        let peek distance = tokens[min (tokens.Length - 1) (index + distance)]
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
        let located start value = {
            Value = value
            Range = { Start = start; End = tokens[max 0 (index - 1)].Range.End }
        }
        let identifier () =
            let token = take ()
            { Value = token.Text; Range = token.Range }
        let isLowerName () = (current ()).Kind = Lexer.Kind.LowerName && not (keywords.Contains(text ()))
        let isUpperName () = (current ()).Kind = Lexer.Kind.UpperName
        let name capital =
            if not (if capital then isUpperName () else isLowerName ()) then
                problem
                    (if capital then "uppercase name" else "lowercase name")
                    "Use an Elm identifier with the expected casing."
            identifier ()
        let enter () =
            depth <- depth + 1
            if depth > maximumNesting then
                problem $"nesting at most {maximumNesting} levels" "Split the expression into smaller definitions."
        let leave result =
            depth <- depth - 1
            result
        let boundary baseline startLine stops =
            ended ()
            || Set.contains (text ()) stops
            || ((current ()).Range.Start.Line > startLine && (current ()).Range.Start.Column <= baseline)
        let indented baseline =
            if
                index > 0
                && (current ()).Range.Start.Line > tokens[index - 1].Range.End.Line
                && (current ()).Range.Start.Column <= baseline
            then
                problem "indented continuation" "Indent this line beyond its enclosing declaration."
        let skipAt baseline value =
            if is value then indented baseline
            skip value
        let nameAt baseline capital =
            indented baseline
            name capital
        let adjacent () = index > 0 && (current ()).Range.Start.Offset = tokens[index - 1].Range.End.Offset
        let fieldName () =
            if not (adjacent ()) then
                problem
                    "field name immediately after '.'"
                    "Remove whitespace or comments between the dot and field name."
            name false
        let qualified capitalOnly =
            let start = (current ()).Range.Start
            let names = ResizeArray<string>()
            let mutable capital = isUpperName ()
            names.Add((name capital).Value)
            let mutable hasMoreSegments = capital
            while hasMoreSegments
                  && is "."
                  && adjacent ()
                  && (peek 1).Range.Start.Offset = (current ()).Range.End.Offset do
                skip "."
                capital <- isUpperName ()
                if capitalOnly && not capital then
                    problem "uppercase module name" "Capitalize each segment of a module name."
                names.Add((name capital).Value)
                hasMoreSegments <- capital
            located start (List.ofSeq names)
        let operator () = (current ()).Kind = Lexer.Kind.Operator && not (reserved.Contains(text ()))
        let exposing () =
            let skip = skipAt 1
            let start = (current ()).Range.Start
            skip "exposing"
            skip "("
            let value =
                if is ".." then
                    skip ".."
                    ExposeAll
                else
                    let items = ResizeArray<Located<Exposed>>()
                    let item () =
                        indented 1
                        let start = (current ()).Range.Start
                        let value =
                            match text (), (current ()).Kind with
                            | "(", _ ->
                                skip "("
                                indented 1
                                if not (operator ()) then problem "operator" "Put an operator in parentheses."
                                let operatorName = identifier ()
                                skip ")"
                                ExposedOperator operatorName
                            | _, Lexer.Kind.UpperName ->
                                let typeName = name true
                                let exposesConstructors = is "("
                                if exposesConstructors then
                                    skip "("
                                    skip ".."
                                    skip ")"
                                ExposedType(typeName, exposesConstructors)
                            | _ -> ExposedValue(name false)
                        located start value
                    items.Add(item ())
                    while is "," do
                        skip ","
                        items.Add(item ())
                    Explicit(List.ofSeq items)
            skip ")"
            located start value
        let rec typeExpression baseline stops =
            let skip = skipAt baseline
            enter ()
            indented baseline
            let start = (current ()).Range.Start
            let first = typeAtom baseline
            let arguments = ResizeArray<Located<TypeSyntax>>()
            while not (boundary baseline start.Line stops) && (isLowerName () || isUpperName () || is "(" || is "{") do
                arguments.Add(typeAtom baseline)
            let applied =
                if arguments.Count = 0 then first else located start (TypeApplication(first, List.ofSeq arguments))
            let result =
                if is "->" && not (Set.contains "->" stops) then
                    skip "->"
                    located start (FunctionType(applied, typeExpression baseline stops))
                else
                    applied
            leave result

        and typeAtom baseline =
            let skip = skipAt baseline
            indented baseline
            let start = (current ()).Range.Start
            match (current ()).Kind, text () with
            | Lexer.Kind.LowerName, _ when isLowerName () -> located start (TypeVariable(name false))
            | Lexer.Kind.UpperName, _ -> located start (TypeName(qualified false))
            | _, "(" ->
                skip "("
                let items = ResizeArray<Located<TypeSyntax>>()
                if not (is ")") then
                    items.Add(typeExpression baseline commaOrRound)
                    while is "," do
                        skip ","
                        items.Add(typeExpression baseline commaOrRound)
                skip ")"
                match List.ofSeq items with
                | [] -> located start UnitType
                | [ item ] -> { item with Range = (located start ()).Range }
                | values -> located start (TupleType values)
            | _, "{" ->
                skip "{"
                let extension =
                    if isLowerName () && (peek 1).Text = "|" then
                        let extensionName = name false
                        skip "|"
                        Some extensionName
                    else
                        None
                let fields = ResizeArray<Located<TypeField>>()
                if extension.IsSome && is "}" then problem "record field" "Add at least one field after '|'."
                if not (is "}") then
                    fields.Add(typeField baseline)
                    while is "," do
                        skip ","
                        fields.Add(typeField baseline)
                skip "}"
                located start (RecordType(extension, List.ofSeq fields))
            | _ -> problem "type" "Use a type name, tuple or record type."

        and typeField baseline : Located<TypeField> =
            let skip = skipAt baseline
            indented baseline
            let start = (current ()).Range.Start
            let fieldName = name false
            skip ":"
            let fieldType = typeExpression baseline commaOrCurly
            located start { Name = fieldName; Type = fieldType }

        and pattern baseline stops =
            let skip = skipAt baseline
            enter ()
            let start = (current ()).Range.Start
            let first = patternAtom baseline
            let mutable result =
                match first.Value with
                | ConstructorPattern(constructorName, []) ->
                    let arguments = ResizeArray<Located<Pattern>>()
                    while not (boundary baseline start.Line stops) && patternStart () do
                        arguments.Add(patternAtom baseline)
                    located start (ConstructorPattern(constructorName, List.ofSeq arguments))
                | _ -> first
            if is "::" && not (Set.contains "::" stops) then
                skip "::"
                indented baseline
                result <- located start (ConsPattern(result, pattern baseline (Set.add "as" stops)))
            if is "as" && not (Set.contains "as" stops) then
                skip "as"
                result <- located start (AliasPattern(result, nameAt baseline false))
            leave result

        and patternStart () =
            isLowerName ()
            || isUpperName ()
            || List.contains (current ()).Kind [
                Lexer.Kind.Wildcard
                Lexer.Kind.Number
                Lexer.Kind.String
                Lexer.Kind.Character
            ]
            || List.contains (text ()) [ "("; "["; "{"; "-" ]

        and patternAtom baseline =
            // A caller may start a sibling at the block column. Only tokens
            // after the pattern's opener are continuations of that pattern.
            let skip = skipAt baseline
            let start = (current ()).Range.Start
            let value =
                match (current ()).Kind, text () with
                | Lexer.Kind.LowerName, _ when isLowerName () -> VariablePattern(name false)
                | Lexer.Kind.UpperName, _ -> ConstructorPattern(qualified false, [])
                | Lexer.Kind.Wildcard, _ ->
                    take () |> ignore
                    WildcardPattern
                | Lexer.Kind.Number, _ ->
                    let token = take ()
                    match Lexer.number token.Text with
                    | Integer value -> NumberPattern(Integer value)
                    | FloatingPoint _ ->
                        Lexer.fail
                            token.Range
                            "integer pattern"
                            $"'{token.Text}'"
                            "Only integer numbers are allowed in patterns."
                | Lexer.Kind.String, _ -> StringPattern(Lexer.literal (take ()).Text)
                | Lexer.Kind.Character, _ -> CharacterPattern(Rune.GetRuneAt(Lexer.literal (take ()).Text, 0))
                | _, "-" -> problem "pattern" "A pattern cannot be a negative number. Compare with == instead."
                | _, ("(" | "[") -> groupedPattern baseline
                | _, "{" ->
                    take () |> ignore
                    let names = ResizeArray<Identifier>()
                    names.Add(nameAt baseline false)
                    while is "," do
                        skip ","
                        names.Add(nameAt baseline false)
                    skip "}"
                    RecordPattern(List.ofSeq names)
                | _ -> problem "pattern" "Use a name, literal, constructor, tuple, list or record pattern."
            located start value

        and groupedPattern baseline =
            let skip = skipAt baseline
            let isList = is "["
            let close = if isList then "]" else ")"
            take () |> ignore
            let items = ResizeArray<Located<Pattern>>()
            let item () =
                indented baseline
                pattern baseline (if isList then commaOrSquare else commaOrRound)
            if not (is close) then
                items.Add(item ())
                while is "," do
                    skip ","
                    items.Add(item ())
            skip close
            match isList, List.ofSeq items with
            | true, values -> ListPattern values
            | false, [] -> UnitPattern
            | false, [ item ] -> item.Value
            | false, values -> TuplePattern values

        and expression baseline stops =
            enter ()
            indented baseline
            let start = (current ()).Range.Start
            if boundary baseline start.Line stops then
                problem "expression" "Add an expression indented beyond its declaration."
            let first = application baseline stops
            let chain = ResizeArray<Identifier * Located<Expression>>()
            while not (boundary baseline start.Line stops) && operator () do
                let operatorName = identifier ()
                chain.Add(operatorName, application baseline stops)
            if is "=" then problem "operator such as ==" "Use == for equality; = only introduces a definition."
            let result = if chain.Count = 0 then first else located start (OperatorChain(first, List.ofSeq chain))
            leave result

        and atomStart () =
            isLowerName ()
            || isUpperName ()
            || List.contains (current ()).Kind [ Lexer.Kind.Number; Lexer.Kind.String; Lexer.Kind.Character ]
            || List.contains (text ()) [ "("; "["; "{"; "." ]

        and application baseline stops =
            let start = (current ()).Range.Start
            let first = term baseline stops
            let arguments = ResizeArray<Located<Expression>>()
            let mutable hasMoreArguments = true
            while hasMoreArguments && not (boundary baseline start.Line stops) do
                let negativeArgument =
                    is "-" && not (adjacent ()) && (peek 1).Range.Start.Offset = (current ()).Range.End.Offset
                if atomStart () || negativeArgument then
                    arguments.Add(term baseline stops)
                else
                    hasMoreArguments <- false
            if arguments.Count = 0 then first else located start (Application(first, List.ofSeq arguments))

        and term baseline stops =
            let skip = skipAt baseline
            enter ()
            indented baseline
            let start = (current ()).Range.Start
            let value =
                match text (), (current ()).Kind with
                | "if", _ -> conditional baseline stops
                | "\\", _ -> lambdaExpression baseline stops
                | "let", _ -> letExpression baseline stops
                | "case", _ -> caseExpression baseline stops
                | "-", _ ->
                    skip "-"
                    Negation(term baseline stops)
                | _ when isLowerName () || isUpperName () -> Reference(qualified false)
                | _, Lexer.Kind.Number -> NumberLiteral(Lexer.number (take ()).Text)
                | _, Lexer.Kind.String -> StringLiteral(Lexer.literal (take ()).Text)
                | _, Lexer.Kind.Character -> CharacterLiteral(Rune.GetRuneAt(Lexer.literal (take ()).Text, 0))
                | ".", _ ->
                    skip "."
                    Accessor(fieldName ())
                | ("(" | "["), _ -> groupedExpression baseline
                | "{", _ -> recordExpression baseline
                | _ -> problem "expression" "Add a literal, name or compound expression."
            let mutable result = located start value
            while is "." && adjacent () do
                skip "."
                result <- located start (FieldAccess(result, fieldName ()))
            leave result

        and lambdaExpression baseline stops =
            let skip = skipAt baseline
            let start = (current ()).Range.Start
            skip "\\"
            let arguments = ResizeArray<Located<Pattern>>()
            indented baseline
            arguments.Add(patternAtom baseline)
            while not (is "->") && patternStart () && not (boundary baseline start.Line stops) do
                arguments.Add(patternAtom baseline)
            skip "->"
            Lambda(List.ofSeq arguments, expression baseline stops)

        and groupedExpression baseline =
            let skip = skipAt baseline
            let isList = is "["
            let close = if isList then "]" else ")"
            take () |> ignore
            if not isList && operator () && (peek 1).Text = ")" then
                let operatorName = identifier ()
                skip ")"
                OperatorFunction operatorName
            else
                let items = ResizeArray<Located<Expression>>()
                let stops = if isList then commaOrSquare else commaOrRound
                if not (is close) then
                    items.Add(expression baseline stops)
                    while is "," do
                        skip ","
                        items.Add(expression baseline stops)
                skip close
                match isList, List.ofSeq items with
                | true, values -> ListExpression values
                | false, [] -> UnitExpression
                | false, [ item ] -> item.Value
                | false, values -> TupleExpression values

        and conditional baseline stops =
            let skip = skipAt baseline
            let alternatives = ResizeArray<Position * Located<Expression> * Located<Expression>>()
            // Only actual nesting consumes the recursion budget. An else-if spine
            // has no recursive parser calls, regardless of its number of clauses.
            while is "if" do
                let start = (current ()).Range.Start
                skip "if"
                let condition = expression baseline (Set.add "then" stops)
                skip "then"
                let whenTrue = expression baseline (Set.add "else" stops)
                skip "else"
                alternatives.Add(start, condition, whenTrue)
            let mutable tail = expression baseline stops
            for i in alternatives.Count - 1 .. -1 .. 0 do
                let start, condition, whenTrue = alternatives[i]
                tail <- {
                    Value = IfExpression(condition, whenTrue, tail)
                    Range = { Start = start; End = tail.Range.End }
                }
            tail.Value

        and recordExpression baseline =
            let skip = skipAt baseline
            skip "{"
            let extension =
                if isLowerName () && (peek 1).Text = "|" then
                    let recordName = name false
                    skip "|"
                    Some recordName
                else
                    None
            let fields = ResizeArray<Located<RecordField>>()
            if extension.IsSome && is "}" then problem "record field" "Add at least one field after '|'."
            if not (is "}") then
                fields.Add(recordField baseline)
                while is "," do
                    skip ","
                    fields.Add(recordField baseline)
            skip "}"
            match extension with
            | None -> RecordExpression(List.ofSeq fields)
            | Some recordName -> RecordUpdate(recordName, List.ofSeq fields)

        and recordField baseline : Located<RecordField> =
            let skip = skipAt baseline
            indented baseline
            let start = (current ()).Range.Start
            let fieldName = name false
            skip "="
            let value = expression baseline commaOrCurly
            located start { Name = fieldName; Expression = value }

        and letExpression baseline stops =
            let skip = skipAt baseline
            let start = (current ()).Range.Start.Column
            skip "let"
            let indent = (current ()).Range.Start.Column
            if indent <= baseline then
                problem "indented let declaration" "Indent declarations beyond the enclosing definition."
            if indent <= start then problem "indented let declaration" "Indent declarations further than 'let'."
            let declarations = ResizeArray<Located<Declaration>>()
            declarations.Add(valueDeclaration indent)
            while not (is "in") && not (ended ()) && (current ()).Range.Start.Column = indent do
                declarations.Add(valueDeclaration indent)
            skip "in"
            LetExpression(List.ofSeq declarations, expression baseline stops)

        and caseExpression baseline stops =
            let skip = skipAt baseline
            skip "case"
            let subject = expression baseline (Set.add "of" stops)
            skip "of"
            let indent = (current ()).Range.Start.Column
            if indent <= baseline then problem "indented case branch" "Indent branches beyond the enclosing definition."
            let branches = ResizeArray<Located<CaseBranch>>()
            branches.Add(branch indent stops)
            while not (ended ()) && not (Set.contains (text ()) stops) && (current ()).Range.Start.Column = indent do
                branches.Add(branch indent stops)
            CaseExpression(subject, List.ofSeq branches)

        and branch indent stops : Located<CaseBranch> =
            let skip = skipAt indent
            let start = (current ()).Range.Start
            let branchPattern = pattern indent (Set.add "->" stops)
            skip "->"
            let body = expression indent stops
            located start { Pattern = branchPattern; Body = body }

        and valueDeclaration indent =
            let skip = skipAt indent
            let start = (current ()).Range.Start
            let named = isLowerName ()
            let head =
                if named then
                    Named(name false, [])
                elif indent = 1 && patternStart () then
                    problem
                        "name of a declaration"
                        "A pattern can only take a value apart inside a 'let'. Name the whole value here."
                else
                    Destructuring(pattern indent equals)
            let value =
                match head with
                | Named(valueName, _) when is ":" ->
                    skip ":"
                    TypeAnnotation(valueName, typeExpression indent Set.empty)
                | _ ->
                    let head =
                        match head with
                        | Named(valueName, _) ->
                            let arguments = ResizeArray<Located<Pattern>>()
                            while not (is "=") && patternStart () && not (boundary indent start.Line Set.empty) do
                                arguments.Add(patternAtom indent)
                            Named(valueName, List.ofSeq arguments)
                        | Destructuring _ -> head
                    skip "="
                    definitionBody indent head
            located start value

        and definitionBody indent head =
            let bodyStart = index
            let conditions = ResizeArray<Located<Condition>>()
            let mutable isReadingCondition = is "requires" || is "ensures"
            let mutable isBareKeyword = false
            while isReadingCondition && not isBareKeyword do
                let conditionStart = (current ()).Range.Start
                let kind = if is "requires" then Requires else Ensures
                take () |> ignore
                // A bare keyword can be an ordinary reference or call, not a condition without a body.
                if ended () || (current ()).Range.Start.Column <= conditionStart.Column then
                    isBareKeyword <- true
                else
                    let body = expression conditionStart.Column inWord
                    conditions.Add(located conditionStart { Kind = kind; Body = body })
                    isReadingCondition <-
                        not (ended ()) && (current ()).Range.Start.Column > indent && (is "requires" || is "ensures")
            if isBareKeyword then conditions.Clear()
            if conditions.Count > 0 && not (ended ()) && (current ()).Range.Start.Column > indent then
                if indent <> 1 then
                    problem
                        "conditions at the start of a top-level definition"
                        "Move requires and ensures out of this local definition."
                let hasRequires = conditions |> Seq.exists (fun condition -> condition.Value.Kind = Requires)
                match head with
                | Named(_, []) when hasRequires ->
                    problem "requires on a function with arguments" "Use ensures for a value without arguments."
                | Named _
                | Destructuring _ -> ()
                ConditionedValue(head, List.ofSeq conditions, expression indent inWord)
            else
                index <- bodyStart
                ValueDeclaration(head, expression indent inWord)

        /// Set once the header has been read: there, a type may be only a name.
        let inForeign = ref false
        let header () =
            let skip = skipAt 1
            let start = (current ()).Range.Start
            let prefix = text ()
            if List.contains prefix [ "effect"; "port"; "foreign" ] then take () |> ignore
            skip "module"
            indented 1
            if not (isUpperName ()) then problem "module name" "Use an uppercase module name."
            let moduleName = qualified true
            let kind =
                match prefix with
                | "effect" ->
                    skip "where"
                    skip "{"
                    let entry () : Located<ManagerEntry> =
                        let start = (current ()).Range.Start
                        let managerName = nameAt 1 false
                        skip "="
                        let managerType = nameAt 1 true
                        located start { Name = managerName; Type = managerType }
                    let entries = ResizeArray<Located<ManagerEntry>>()
                    entries.Add(entry ())
                    while is "," do
                        skip ","
                        entries.Add(entry ())
                    skip "}"
                    Effect(List.ofSeq entries)
                | "port" -> Port
                | "foreign" ->
                    inForeign.Value <- true
                    Foreign
                | _ -> Ordinary
            let exports = exposing ()
            located start { Kind = kind; Name = moduleName; Exposing = exports }
        let importDeclaration () =
            let skip = skipAt 1
            let start = (current ()).Range.Start
            take () |> ignore
            indented 1
            if not (isUpperName ()) then problem "module name" "Use an uppercase module name."
            let moduleName = qualified true
            let alias =
                if is "as" then
                    skip "as"
                    Some(nameAt 1 true)
                else
                    None
            let exports = if is "exposing" then Some(exposing ()) else None
            located start { Name = moduleName; Alias = alias; Exposing = exports }
        let typeDeclaration () =
            let skip = skipAt 1
            let start = (current ()).Range.Start
            take () |> ignore
            let alias = is "alias"
            if alias then skip "alias"
            let typeName = nameAt 1 true
            let variables = ResizeArray<Identifier>()
            while isLowerName () && not (inForeign.Value && (current ()).Range.Start.Column = 1) do
                variables.Add(nameAt 1 false)
            let value =
                if inForeign.Value && not alias && (ended () || (current ()).Range.Start.Column = 1) then
                    CustomType(typeName, List.ofSeq variables, [])
                else
                    skip "="
                    if alias then
                        TypeAlias(typeName, List.ofSeq variables, typeExpression 1 Set.empty)
                    else
                        let constructor () : Located<Constructor> =
                            indented 1
                            let start = (current ()).Range.Start
                            let constructorName = name true
                            let arguments = ResizeArray<Located<TypeSyntax>>()
                            while not (ended ())
                                  && (current ()).Range.Start.Column > 1
                                  && (isLowerName () || isUpperName () || is "(" || is "{") do
                                arguments.Add(typeAtom 1)
                            located start { Name = constructorName; Arguments = List.ofSeq arguments }
                        let constructors = ResizeArray<Located<Constructor>>()
                        constructors.Add(constructor ())
                        while is "|" do
                            skip "|"
                            constructors.Add(constructor ())
                        CustomType(typeName, List.ofSeq variables, List.ofSeq constructors)
            located start value
        let infixDeclaration () =
            let skip = skipAt 1
            let start = (current ()).Range.Start
            take () |> ignore
            indented 1
            let associativity =
                match text () with
                | "left" ->
                    take () |> ignore
                    Left
                | "right" ->
                    take () |> ignore
                    Right
                | "non" ->
                    take () |> ignore
                    Non
                | _ -> problem "left, right or non" "Choose an operator associativity."
            indented 1
            if (current ()).Kind <> Lexer.Kind.Number || (text ()).Length <> 1 then
                problem "precedence from 0 to 9" "Use a single digit."
            let precedence = int (take ()).Text
            skip "("
            indented 1
            if not (operator ()) then problem "operator" "Put an operator symbol in parentheses."
            let operatorName = identifier ()
            skip ")"
            skip "="
            let functionName = nameAt 1 false
            located start (InfixDeclaration(associativity, precedence, operatorName, functionName))
        let errors = ResizeArray<Error>()
        let damage = ResizeArray<ParseDamage>()
        let declarations = ResizeArray<Located<Declaration>>()
        let imports = ResizeArray<Located<Import>>()
        let mutable moduleHeader = None
        let letClosers = Array.create tokens.Length -1
        let delimiterClosers = Array.create tokens.Length -1
        let openLets = System.Collections.Generic.Stack<int>()
        let delimiters = System.Collections.Generic.Stack<int>()
        let closing =
            function
            | "(" -> ")"
            | "[" -> "]"
            | "{" -> "}"
            | _ -> ""
        do
            for i in 0 .. tokens.Length - 1 do
                match tokens[i].Text with
                | "let" -> openLets.Push i
                | "in" when openLets.Count > 0 -> letClosers[openLets.Pop()] <- i
                | _ -> ()
                if closing tokens[i].Text <> "" then
                    delimiters.Push i
                elif delimiters.Count > 0 && tokens[i].Text = closing tokens[delimiters.Peek()].Text then
                    delimiterClosers[delimiters.Pop()] <- i
        let recover startIndex =
            // Do not mistake an unindented branch, or a damaged let's bindings,
            // for fresh declarations. Unclosed brackets must not hide later ones.
            depth <- 0
            let mutable enclosing = []
            let mutable groupEnd = -1
            for i in startIndex .. index - 1 do
                groupEnd <- max groupEnd delimiterClosers[i]
                if tokens[i].Text = "let" then enclosing <- i :: enclosing
                elif tokens[i].Text = "in" && not enclosing.IsEmpty then enclosing <- enclosing.Tail
            let mutable lets =
                match List.tryLast enclosing with
                | Some opener when letClosers[opener] >= index -> enclosing.Length
                | _ -> 0
            let infixContinuation =
                if
                    tokens[startIndex].Text = "infix" && isAssociativity (text ()) && (peek 1).Kind = Lexer.Kind.Number
                then
                    (current ()).Range.Start.Line
                else
                    -1
            if index <= startIndex && not (ended ()) then index <- index + 1
            let mutable found = false
            while not (ended ()) && not found do
                let fresh =
                    (current ()).Range.Start.Line > tokens[startIndex].Range.Start.Line
                    && (current ()).Range.Start.Column = 1
                if fresh && lets = 0 && index > groupEnd && (current ()).Range.Start.Line <> infixContinuation then
                    let mutable cursor = index
                    let mutable arrow = false
                    let mutable definition = false
                    while cursor < tokens.Length
                          && tokens[cursor].Range.Start.Line = (current ()).Range.Start.Line
                          && not definition do
                        if tokens[cursor].Text = "->" then arrow <- true
                        if tokens[cursor].Text = "=" || tokens[cursor].Text = ":" then definition <- true
                        cursor <- cursor + 1
                    found <-
                        (isLowerName () && not arrow) || List.contains (text ()) [ "type"; "port"; "infix"; "import" ]
                if not found then
                    if is "in" then lets <- max 0 (lets - 1)
                    elif is "let" && lets > 0 then lets <- lets + 1
                    index <- index + 1
        /// What the skipped tokens would have defined, as far as their first few words prove it.
        let describe startIndex =
            let token i = tokens[min i (tokens.Length - 1)]
            let first = token startIndex
            let isName kind i = (token i).Kind = kind && not (keywords.Contains (token i).Text)
            let nothing = {
                Range = { Start = first.Range.Start; End = tokens[max startIndex (index - 1)].Range.End }
                ErrorIndex = errors.Count - 1
                Values = Set.empty
                Types = Set.empty
                Operators = Set.empty
                UnknownBindings = false
                Imports = false
            }
            let unknown = { nothing with UnknownBindings = true }
            // Anything else at the margin was swallowed along with the first declaration.
            let swallowed =
                Seq.exists
                    (fun i -> tokens[i].Range.Start.Column = 1 && tokens[i].Range.Start.Line > first.Range.Start.Line)
                    (seq { startIndex + 1 .. index - 1 })
            let described =
                match first.Text with
                | _ when first.Range.Start.Column <> 1 -> unknown
                | "import" -> { nothing with Imports = true }
                | "type" when (token (startIndex + 1)).Text = "alias" && isName Lexer.Kind.UpperName (startIndex + 2) ->
                    let name = Set.singleton (token (startIndex + 2)).Text
                    { nothing with Types = name; Values = name }
                | "type" when isName Lexer.Kind.UpperName (startIndex + 1) -> {
                    unknown with
                        Types = Set.singleton (token (startIndex + 1)).Text
                  }
                | "port" when isName Lexer.Kind.LowerName (startIndex + 1) -> {
                    nothing with
                        Values = Set.singleton (token (startIndex + 1)).Text
                  }
                | "infix" when
                    (token (startIndex + 3)).Text = "(" && (token (startIndex + 4)).Kind = Lexer.Kind.Operator
                      ->
                      { nothing with Operators = Set.singleton (token (startIndex + 4)).Text }
                | _ when isName Lexer.Kind.LowerName startIndex -> { nothing with Values = Set.singleton first.Text }
                | _ -> unknown
            if swallowed then { described with UnknownBindings = true } else described
        let attempt action =
            let startIndex = index
            try
                action ()
            with Lexer.InvalidSyntax error ->
                errors.Add error
                recover startIndex
                damage.Add(describe startIndex)
        let isInvariantStart () =
            is "invariant"
            && (tokens
                |> Seq.skip (index + 1)
                |> Seq.takeWhile (fun token ->
                    token.Kind <> Lexer.Kind.End
                    && (token.Range.Start.Line = (current ()).Range.Start.Line || token.Range.Start.Column > 1))
                |> Seq.tryFind (fun token -> token.Text = "=" || token.Text = ":" || token.Text = "->")
                |> Option.exists (fun token -> token.Text = "->"))

        let invariantDeclaration () =
            let start = (current ()).Range.Start
            let target =
                declarations
                |> Seq.rev
                |> Seq.tryPick (fun declaration ->
                    match declaration.Value with
                    | InvariantDeclaration(target, _, _)
                    | CustomType(target, _, _) -> Some(Some target)
                    // every other form: an invariant must follow its custom type or another invariant on it.
                    | _ -> Some None)
                |> Option.flatten
            match target with
            | None ->
                problem
                    "invariant immediately after its custom type"
                    "Place invariant PATTERN -> CONDITION after a custom type, not an alias or a value."
            | Some target ->
                skip "invariant"
                let argument = pattern 1 (Set.singleton "->")
                skip "->"
                located start (InvariantDeclaration(target, argument, expression 1 Set.empty))

        let declaration () =
            match text () with
            | "type" -> typeDeclaration ()
            | "invariant" when isInvariantStart () -> invariantDeclaration ()
            | "infix" when isAssociativity (peek 1).Text && (peek 2).Text <> "=" -> infixDeclaration ()
            | "port" ->
                let start = (current ()).Range.Start
                skip "port"
                let identifier = nameAt 1 false
                skipAt 1 ":"
                located start (PortDeclaration(identifier, typeExpression 1 Set.empty))
            | _ -> valueDeclaration 1

        let readHeader () =
            if is "module" || ((is "port" || is "effect" || is "foreign") && (peek 1).Text = "module") then
                attempt (fun () ->
                    if (current ()).Range.Start.Column <> 1 then
                        problem "module header in column 1" "Remove indentation before the module header."
                    moduleHeader <- Some(header ()))
            else
                let origin = { Offset = 0; Line = 1; Column = 1 }
                let synthetic value = { Value = value; Range = { Start = origin; End = origin } }
                moduleHeader <-
                    Some(synthetic { Kind = Ordinary; Name = synthetic [ "Main" ]; Exposing = synthetic ExposeAll })

        member _.Run() : ParseReport =
            readHeader ()
            let mutable allowImports = true
            while not (ended ()) do
                attempt (fun () ->
                    if (current ()).Range.Start.Column <> 1 then
                        problem
                            "declaration in column 1"
                            "Align top-level declarations at column 1; indent continuation lines."
                    if is "import" && allowImports then
                        imports.Add(importDeclaration ())
                    else
                        allowImports <- false
                        declarations.Add(declaration ()))
            if errors.Count = 0 && declarations.Count = 0 && not inForeign.Value then
                attempt (fun () -> problem "declaration" "Add a type or a value. A module cannot be empty.")
            let tree =
                moduleHeader
                |> Option.map (fun header -> {
                    Range = { Start = header.Range.Start; End = (current ()).Range.End }
                    Header = header
                    Imports = List.ofSeq imports
                    Declarations = List.ofSeq declarations
                    Comments = comments
                })
            { Tree = tree; Errors = List.ofSeq errors; Damage = List.ofSeq damage }

    /// Omits damaged declarations; Damage records what they may have defined.
    let parsePartial source : ParseReport = Parsing(source).Run()

    /// Parses a whole module, or gives every syntax error in it.
    let parseModule source : Result<Module, Error list> =
        match parsePartial source with
        | { Tree = Some tree; Errors = [] } -> Ok tree
        | report -> Error report.Errors
