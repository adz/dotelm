/// The solver works out numbers bit by bit, and is slowest at multiplying and dividing unknown ones. Most rules need
/// only sums, comparisons, and a few facts, such as that a remainder is less than the divisor. So a question is first
/// asked of whole numbers, where each such result may be any number for which those facts hold. What is proved for all
/// of these is true of the right one too.
module internal DotElm.Compiler.ChecksFacts

open System.Numerics
open System.Text.RegularExpressions

[<RequireQualifiedAccess>]
type Kind =
    /// With the name of what says that it is too large.
    | Product of overflow: string
    /// With the name of the whole answer, which is 0 for a division by 0.
    | Quotient of answer: string
    /// With the sign of the divisor.
    | Modulo
    /// With the sign of the number.
    | Remainder

/// An operation in a question about bits. `Left` is the number that is divided.
type Use = { Name: string; Kind: Kind; Left: string; Right: string }

let private all (parts: string list) =
    match parts with
    | [ only ] -> only
    | _ -> "(and " + String.concat " " parts + ")"
let private when' (conditions: string list) (consequences: string list) = $"(=> {all conditions} {all consequences})"
let private less (a: string) (b: string) = $"(< {a} {b})"
let private upTo (a: string) (b: string) = $"(<= {a} {b})"
let private same (a: string) (b: string) = $"(= {a} {b})"
let private no (a: string) = $"(not {a})"
let private minus (a: string) = $"(- {a})"
let private number (value: BigInteger) = if value.Sign < 0 then $"(- {-value})" else string value

let private isWritten (text: string) = not (System.Char.IsLetter text[0])

/// The facts are the same for numbers of any width, so that a test can go through every small number.
type Facts(width: int) =
    let size = BigInteger.One <<< width
    let highest = (BigInteger.One <<< (width - 1)) - BigInteger.One
    let lowest = -highest - BigInteger.One
    let zero, one, least = number BigInteger.Zero, number BigInteger.One, number lowest
    let positive value = less zero value
    let negative value = less value zero
    let atLeastZero value = upTo zero value
    let atMostZero value = upTo value zero

    let product (left: string) (right: string) (result: string) (tooLarge: string) =
        // Two numbers of half the width always fit.
        let small value =
            let limit = BigInteger.One <<< (width / 2 - 1)
            all [ upTo (number -limit) value; upTo value (number limit) ]
        let fits = no tooLarge
        [
            when' [ $"(or {same left zero} {same right zero})" ] [ same result zero; fits ]
            when' [ same left one ] [ same result right; fits ]
            when' [ same right one ] [ same result left; fits ]
            when' [ small left; small right ] [ fits ]
            when' [ fits; positive left; positive right ] [ upTo left result; upTo right result ]
            when' [ fits; negative left; negative right ] [ positive result ]
            when' [ fits; positive left; negative right ] [ upTo result right; upTo result (minus left) ]
            when' [ fits; negative left; positive right ] [ upTo result left; upTo result (minus right) ]
        ]

    /// `times` is the quotient times a divisor that is known, so the solver has only to multiply by it.
    let exactly (n: string) (q: string) (divisor: BigInteger) =
        let c = number divisor
        let times = $"(* {c} {q})"
        [
            when' [ atLeastZero n ] [ atLeastZero times; upTo times n; less $"(- {n} {times})" c ]
            when' [ atMostZero n ] [ upTo n times; atMostZero times; less $"(- {times} {n})" c ]
        ]

    let quotient (n: string) (d: string) (q: string) = [
        when' [ positive d; atLeastZero n ] [ atLeastZero q; upTo q n ]
        when' [ positive d; atMostZero n ] [ upTo n q; atMostZero q ]
        when' [ less one d; positive n ] [ less q n ]
        when' [ less one d; negative n ] [ less n q ]
        when' [ atLeastZero n; less n d ] [ same q zero ]
        when' [ positive d; upTo d n ] [ positive q ]
        when' [ same d one ] [ same q n ]
        when' [ negative d; atLeastZero n ] [ upTo (minus n) q; atMostZero q ]
        when' [ negative d; atMostZero n; no (same n least) ] [ atLeastZero q; upTo q (minus n) ]
    ]

    let modulo (n: string) (d: string) (r: string) = [
        when' [ positive d ] [ atLeastZero r; less r d ]
        when' [ negative d ] [ less d r; atMostZero r ]
        when' [ atLeastZero n; less n d ] [ same r n ]
        when' [ positive d; atLeastZero n ] [ upTo r n ]
    ]

    let remainder (n: string) (d: string) (r: string) = [
        when' [ positive d ] [ less (minus d) r; less r d ]
        when' [ negative d ] [ less d r ]
        when' [ negative d; no (same d least) ] [ less r (minus d) ]
        when' [ no (same d zero); atLeastZero n ] [ atLeastZero r; upTo r n ]
        when' [ no (same d zero); atMostZero n ] [ upTo n r; atMostZero r ]
        when' [ atLeastZero n; less n d ] [ same r n ]
    ]

    /// Two products with a factor in common.
    let bothProducts factor (first, firstResult, firstLarge) (second, secondResult, secondLarge) = [
        when' [ atLeastZero factor; upTo first second; no firstLarge; no secondLarge ] [ upTo firstResult secondResult ]
        when' [ atLeastZero factor; atLeastZero first; upTo first second; no secondLarge ] [ no firstLarge ]
    ]

    let productOfQuotient (n: string) (d: string) (result: string, tooLarge: string) = [
        when' [ no (same d zero); no (same n least) ] [ no tooLarge ]
        when' [ no (same d zero); atLeastZero n ] [ atLeastZero result; upTo result n ]
        when' [ no (same d zero); no (same n least); atMostZero n ] [ upTo n result; atMostZero result ]
        when' [ positive d; atLeastZero n ] [ less $"(- {n} {result})" d ]
    ]

    /// A sum or a difference that is too large goes on from the other end, as in compiled code.
    let around (value: string) =
        let above, below = less (number highest) value, less value (number lowest)
        $"(ite {above} (- {value} {size}) (ite {below} (+ {value} {size}) {value}))"
    let isOutside (value: string) = $"(or {less (number highest) value} {less value (number lowest)})"
    /// Text of a question about bits. A number stays itself, and a name does too.
    let signed (text: string) =
        let found = Regex.Match(text, @"^\(_ bv(\d+) \d+\)$")
        if found.Success then
            let value = BigInteger.Parse found.Groups[1].Value
            number (if value > highest then value - size else value)
        else
            text

    /// That a number is one of this width.
    member _.InRange name = all [ upTo (number lowest) name; upTo name (number highest) ]

    /// A step of a question about bits, as one about whole numbers: what it is, or nothing when that is not known.
    member _.Whole(step: string) : string option =
        let parts = [ for part in Regex.Matches(step, @"\(_ bv\d+ \d+\)|[^\s()]+") -> signed part.Value ]
        match parts with
        | [ "bvadd"; a; b ] -> Some(around $"(+ {a} {b})")
        | [ "bvsub"; a; b ] -> Some(around $"(- {a} {b})")
        | [ "bvsaddo"; a; b ] -> Some(isOutside $"(+ {a} {b})")
        | [ "bvssubo"; a; b ] -> Some(isOutside $"(- {a} {b})")
        | [ "bvslt"; a; b ] -> Some(less a b)
        | ("and" | "or" | "xor" | "not" | "ite" | "=" as name) :: rest ->
            Some("(" + String.concat " " (name :: rest) + ")")
        | _ -> None

    /// What is true of the result by itself.
    member _.Of(it: Use) =
        let left, right = signed it.Left, signed it.Right
        match it.Kind with
        | Kind.Product tooLarge when isWritten left || isWritten right ->
            let result = $"(* {left} {right})"
            [ same tooLarge (isOutside result); when' [ no tooLarge ] [ same it.Name result ] ]
        | Kind.Product tooLarge -> product left right it.Name tooLarge
        | Kind.Quotient _ ->
            quotient left right it.Name
            @ (match BigInteger.TryParse right with
               | true, divisor when divisor > BigInteger.One -> exactly left it.Name divisor
               | _ -> [])
        | Kind.Modulo -> modulo left right it.Name
        | Kind.Remainder -> remainder left right it.Name

    /// What is true of two results together, for this order of the two.
    member _.Between(first: Use, second: Use) =
        let first = { first with Left = signed first.Left; Right = signed first.Right }
        let second = { second with Left = signed second.Left; Right = signed second.Right }
        match first.Kind, second.Kind with
        | Kind.Product firstLarge, Kind.Product secondLarge -> [
            for factor, one in [ first.Left, first.Right; first.Right, first.Left ] do
                for other, two in [ second.Left, second.Right; second.Right, second.Left ] do
                    if factor = other then
                        yield! bothProducts factor (one, first.Name, firstLarge) (two, second.Name, secondLarge)
          ]
        | Kind.Quotient _, Kind.Quotient _ -> [
            if first.Right = second.Right then
                when' [ positive first.Right; upTo first.Left second.Left ] [ upTo first.Name second.Name ]
            if first.Left = second.Left then
                when' [ atLeastZero first.Left; positive first.Right; upTo first.Right second.Right ] [
                    upTo second.Name first.Name
                ]
          ]
        | Kind.Quotient answer, Kind.Product tooLarge -> [
            if List.contains (second.Left, second.Right) [ answer, first.Right; first.Right, answer ] then
                yield! productOfQuotient first.Left first.Right (second.Name, tooLarge)
            // Multiplied, and divided by the same again.
            for factor, other in [ second.Left, second.Right; second.Right, second.Left ] do
                if first.Left = second.Name && first.Right = factor then
                    when' [ no tooLarge; no (same factor zero) ] [ same first.Name other ]
          ]
        | _ -> []

/// Beyond this many operations, only what is true of each by itself is said.
let private most = 24

/// Everything that is said of these operations together.
let between (facts: Facts) (uses: Use list) =
    if uses.Length > most then
        []
    else
        [
            for first in uses do
                for second in uses do
                    if first.Name <> second.Name then yield! facts.Between(first, second)
        ]
