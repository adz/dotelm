module Trial.Lower

open Trial.Core

type Value = { Ty: Ty; Op: Atom }

and Atom =
    | Num of int64
    | Boolean of bool
    | Local of string
    | Default
    | Binary of string * Value * Value
    | Invoke of string * Ty list * Value list
    | Apply of Value * Value list
    | New of string * Ty list * Value list
    | Get of Value * string
    | Closure of string * Ty list * Value list

type Statement =
    | Set of string * Value
    | Branch of Value * Statement list * Statement list
    | Switch of Value * (int64 * Statement list) list * Statement list
    | Return of Value
    | Recur of Value list

type Method =
    { Name: string
      Parameters: string list
      Args: (string * Ty) list
      Result: Ty
      Locals: (string * Ty) list
      Code: Statement list
      Instance: bool }

type Class =
    { Name: string
      Parameters: string list
      Fields: (string * Ty) list
      Methods: Method list }

type Module =
    { Classes: Class list
      Methods: Method list }

let value t op = { Ty = t; Op = op }

let lower (source: Trial.Core.Module) =
    let classes = ResizeArray<Class>()
    let mutable serial = 0

    let fresh prefix =
        serial <- serial + 1
        prefix + string serial

    let rec lowerMethod name parameters args result instance owner captures body =
        let locals = ResizeArray<string * Ty>()

        let local t =
            let n = fresh "tmp" in
            locals.Add(n, t)
            n

        let read t n = value t (Local n)
        let self = read (Named(owner, List.map V parameters)) "self"

        let env =
            [ for n, t in args -> n, read t n ]
            @ [ for n, t in captures -> n, value t (Get(self, n)) ]
            |> Map.ofList

        let rec expr env (x: Expr) : Statement list * Value =
            let finish op = [], value x.Ty op

            let values xs =
                // Bind each subexpression before evaluating the next: no duplicated effects or work.
                (([], []), xs)
                ||> List.fold (fun (code, vs) x ->
                    let c, v = expr env x
                    let n = local v.Ty
                    code @ c @ [ Set(n, v) ], vs @ [ read v.Ty n ])

            match x.Node with
            | Int n -> finish (Num n)
            | Bool b -> finish (Boolean b)
            | Var n -> [], Map.find n env
            | Op(s, a, b) -> let c, vs = values [ a; b ] in c, value x.Ty (Binary(s, vs[0], vs[1]))
            | Call("default", _, []) -> finish Default
            | Call(n, ts, xs) -> let c, vs = values xs in c, value x.Ty (Invoke(n, ts, vs))
            | Trial.Core.Apply(f, xs) -> let c, vs = values (f :: xs) in c, value x.Ty (Apply(vs.Head, vs.Tail))
            | Make(n, ts, xs) -> let c, vs = values xs in c, value x.Ty (New(n, ts, vs))
            | Field(a, n) -> let c, v = expr env a in c, value x.Ty (Get(v, n))
            | Let(n, a, b) ->
                let c, v = expr env a
                let target = local a.Ty
                let rest, r = expr (Map.add n (read a.Ty target) env) b
                c @ [ Set(target, v) ] @ rest, r
            | If(c, a, b) ->
                let cc, cv = expr env c
                let ac, av = expr env a
                let bc, bv = expr env b
                let target = local x.Ty
                cc @ [ Branch(cv, ac @ [ Set(target, av) ], bc @ [ Set(target, bv) ]) ], read x.Ty target
            | Case(x, bs, d) ->
                let cc, cv = expr env x
                let target = local d.Ty

                let branch e =
                    let c, v = expr env e in c @ [ Set(target, v) ]

                cc
                @ [ Switch(value I (Get(cv, "tag")), List.map (fun (n, b) -> n, branch b) bs, branch d) ],
                read d.Ty target
            | Update(x, fs) ->
                let c, v = expr env x
                let target = local x.Ty

                let name, ts =
                    match x.Ty with
                    | Named(n, ts) -> n, ts
                    | _ -> failwith "record"

                let definition = source.Data |> List.find (fun d -> d.Name = name)
                let mapping = Map.ofList (List.zip definition.Parameters ts)

                let fields =
                    definition.Fields
                    |> List.map (fun (n, t) ->
                        match List.tryFind (fun (k, _) -> k = n) fs with
                        | Some(_, x) -> x
                        | None -> Trial.Core.field (substitute mapping t) (Trial.Core.v x.Ty target) n)

                let rest, vs =
                    let env = Map.add target (read x.Ty target) env

                    (([], []), fields)
                    ||> List.fold (fun (c, vs) x -> let cc, v = expr env x in c @ cc, vs @ [ v ])

                c @ [ Set(target, v) ] @ rest, value x.Ty (New(name, ts, vs))
            | Partial(n, ts, supplied) ->
                let f = source.Functions |> List.find (fun f -> f.Name = n)
                let mapping = Map.ofList (List.zip f.Parameters ts)

                let suppliedNames =
                    supplied |> List.mapi (fun j x -> fresh ("partial" + string j), x)

                let remaining =
                    f.Args
                    |> List.skip supplied.Length
                    |> List.map (fun (n, t) -> n, substitute mapping t)

                let body = Trial.Core.call x.Ty n ts [] // replaced with the actual result below

                let call =
                    { body with
                        Ty = substitute mapping f.Result
                        Node =
                            Call(
                                n,
                                ts,
                                (suppliedNames |> List.map (fun (n, x) -> Trial.Core.v x.Ty n))
                                @ (remaining |> List.map (fun (n, t) -> Trial.Core.v t n))
                            ) }

                let expanded = Trial.Core.lambda remaining call

                let expanded =
                    List.foldBack (fun (n, a) b -> Trial.Core.bind n a b) suppliedNames expanded

                expr env expanded
            | Lambda(args, b) ->
                let captured = free (Set.ofList (List.map fst args)) b
                let className = fresh "Closure"
                let ts = List.map V parameters
                let method = lowerMethod "Invoke" parameters args b.Ty true className captured b

                classes.Add
                    { Name = className
                      Parameters = parameters
                      Fields = captured
                      Methods = [ method ] }

                [], value x.Ty (Closure(className, ts, captured |> List.map (fun (n, _) -> Map.find n env)))

        let rec tail env (x: Expr) =
            match x.Node with
            | Call(n, ts, xs) when n = name && ts = List.map V parameters && not instance ->
                let code, vs =
                    (([], []), xs)
                    ||> List.fold (fun (c, vs) x ->
                        let cc, v = expr env x
                        let n = local v.Ty
                        c @ cc @ [ Set(n, v) ], vs @ [ read v.Ty n ])

                code @ [ Recur vs ]
            | Let(n, a, b) ->
                let c, v = expr env a
                let target = local a.Ty
                c @ [ Set(target, v) ] @ tail (Map.add n (read a.Ty target) env) b
            | If(c, a, b) -> let cc, cv = expr env c in cc @ [ Branch(cv, tail env a, tail env b) ]
            | Case(x, bs, d) ->
                let cc, cv = expr env x

                cc
                @ [ Switch(value I (Get(cv, "tag")), List.map (fun (n, b) -> n, tail env b) bs, tail env d) ]
            | _ -> let c, v = expr env x in c @ [ Return v ]

        let code = tail env body

        { Name = name
          Parameters = (if instance then [] else parameters)
          Args = args
          Result = result
          Locals = List.ofSeq locals
          Code = code
          Instance = instance }

    let methods =
        source.Functions
        |> List.map (fun f -> lowerMethod f.Name f.Parameters f.Args f.Result false "Program" [] f.Body)

    { Classes =
        (source.Data
         |> List.map (fun d ->
             { Name = d.Name
               Parameters = d.Parameters
               Fields = d.Fields
               Methods = [] }))
        @ List.ofSeq classes
      Methods = methods }
