module Transaction.Protocol exposing (Op(..), Outcome(..), Phase(..), Reply, next, op, start)

{-| Which calls make a transaction, and in what order: an `update` whose messages are SQLite's replies. It makes no call
itself, so that checks/TransactionChecks.elm can prove what it does after any reply.
-}


type Op statement
    = Begin
    | Execute statement
    | Commit
    | Rollback


{-| What went wrong, if anything, and whether a transaction is open now. Some errors make SQLite undo it by itself.
-}
type alias Reply =
    { problem : Maybe String, open : Bool }


type Outcome
    = Committed
    | Undone String
    | Broken String


type Phase statement
    = Beginning (List statement)
    | Working statement (List statement)
    | Committing
    | Undoing String
    | Ended Outcome


start : List statement -> Phase statement
start =
    Beginning


{-| The next call, until there is none.
-}
op : Phase statement -> Maybe (Op statement)
op phase =
    case phase of
        Beginning _ ->
            Just Begin

        Working statement _ ->
            Just (Execute statement)

        Committing ->
            Just Commit

        Undoing _ ->
            Just Rollback

        Ended _ ->
            Nothing


next : Reply -> Phase statement -> Phase statement
next reply phase =
    case ( phase, reply.problem ) of
        ( Beginning statements, Nothing ) ->
            if reply.open then
                continue statements

            else
                Ended (Undone "no transaction was begun")

        ( Working _ rest, Nothing ) ->
            if reply.open then
                continue rest

            else
                Ended (Broken "a statement ended the transaction, and what came before it may stay")

        ( Committing, Nothing ) ->
            if reply.open then
                Undoing "the transaction was not committed"

            else
                Ended Committed

        ( Undoing problem, _ ) ->
            if reply.open then
                Ended (Broken problem)

            else
                Ended (Undone problem)

        ( Ended outcome, _ ) ->
            Ended outcome

        ( _, Just problem ) ->
            if reply.open then
                Undoing problem

            else
                Ended (Undone problem)


continue : List statement -> Phase statement
continue statements =
    case statements of
        [] ->
            Committing

        first :: rest ->
            Working first rest
