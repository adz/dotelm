module Trial.Core

// This core describes values and expressions, not CLR instructions or syntax.
type Ty =
    | I
    | B
    | V of string
    | Named of string * Ty list
    | Fn of Ty list * Ty

type Expr = { Ty: Ty; Node: Node }

and Node =
    | Int of int64
    | Bool of bool
    | Var of string
    | Op of string * Expr * Expr
    | If of Expr * Expr * Expr
    | Let of string * Expr * Expr
    | Call of string * Ty list * Expr list
    | Apply of Expr * Expr list
    | Lambda of (string * Ty) list * Expr
    | Partial of string * Ty list * Expr list
    | Make of string * Ty list * Expr list
    | Field of Expr * string
    | Update of Expr * (string * Expr) list
    | Case of Expr * (int64 * Expr) list * Expr

type Data =
    { Name: string
      Parameters: string list
      Fields: (string * Ty) list }

type Function =
    { Name: string
      Parameters: string list
      Args: (string * Ty) list
      Result: Ty
      Body: Expr }

type Module =
    { Data: Data list
      Functions: Function list }

let e t n = { Ty = t; Node = n }
let i n = e I (Int n)
let v t n = e t (Var n)

let op s a b =
    e
        (if List.contains s [ "<"; ">"; "=="; "<="; ">="; "!=" ] then
             B
         else
             I)
        (Op(s, a, b))

let iff c a b = e a.Ty (If(c, a, b))
let bind n a b = e b.Ty (Let(n, a, b))
let call t n ts xs = e t (Call(n, ts, xs))
let field t x n = e t (Field(x, n))
let make n ts xs = e (Named(n, ts)) (Make(n, ts, xs))
let apply t f xs = e t (Apply(f, xs))

let lambda args body =
    e (Fn(List.map snd args, body.Ty)) (Lambda(args, body))

let fn n ps args body =
    { Name = n
      Parameters = ps
      Args = args
      Result = body.Ty
      Body = body }

let rec substitute mapping =
    function
    | V n as t -> Map.tryFind n mapping |> Option.defaultValue t
    | Named(n, ts) -> Named(n, List.map (substitute mapping) ts)
    | Fn(xs, r) -> Fn(List.map (substitute mapping) xs, substitute mapping r)
    | t -> t

let rec free bound expr =
    let many xs =
        xs |> List.collect (free bound) |> List.distinct

    match expr.Node with
    | Var n when not (Set.contains n bound) -> [ n, expr.Ty ]
    | Var _
    | Int _
    | Bool _ -> []
    | Op(_, a, b) -> many [ a; b ]
    | If(a, b, c) -> many [ a; b; c ]
    | Let(n, a, b) -> free bound a @ free (Set.add n bound) b |> List.distinct
    | Call(_, _, xs)
    | Partial(_, _, xs)
    | Make(_, _, xs) -> many xs
    | Apply(f, xs) -> many (f :: xs)
    | Lambda(args, b) -> free (Set.union bound (Set.ofList (List.map fst args))) b
    | Field(x, _) -> many [ x ]
    | Update(x, fs) -> many (x :: List.map snd fs)
    | Case(x, bs, d) -> many (x :: d :: List.map snd bs)
