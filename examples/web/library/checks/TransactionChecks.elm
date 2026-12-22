module TransactionChecks exposing (committedMeansCommitted, everyCallAllowed, nothingSkipped, startsRight, staysRight)

{-| What `Transaction.Protocol` does in every phase and after every reply. SQLite itself says whether a transaction is
open, so nothing is assumed about when it undoes one.
-}

import Transaction.Protocol as Protocol exposing (Op(..), Outcome(..), Phase(..), Reply)


{-| Whether a phase is right about a transaction being open.
-}
right : Phase String -> Bool -> Bool
right phase open =
    case phase of
        Beginning _ ->
            not open

        Working _ _ ->
            open

        Committing ->
            open

        Undoing _ ->
            open

        Ended (Broken _) ->
            True

        Ended _ ->
            not open


{-| The statements still to be run.
-}
left : Phase String -> List String
left phase =
    case phase of
        Beginning all ->
            all

        Working first rest ->
            first :: rest

        _ ->
            []


startsRight : List String -> Bool
startsRight statements =
    right (Protocol.start statements) False && left (Protocol.start statements) == statements


{-| Begin only outside a transaction, everything else only inside one.
-}
everyCallAllowed : Phase String -> Bool -> Bool
everyCallAllowed phase open =
    not (right phase open)
        || (case Protocol.op phase of
                Nothing ->
                    True

                Just Begin ->
                    not open

                Just _ ->
                    open
           )


staysRight : Phase String -> Reply -> Bool
staysRight phase reply =
    Protocol.op phase == Nothing || right (Protocol.next reply phase) reply.open


{-| Each statement is run, and running it leaves the ones after it.
-}
nothingSkipped : Phase String -> Bool
nothingSkipped phase =
    let
        after =
            left (Protocol.next { problem = Nothing, open = True } phase)
    in
    case phase of
        Beginning all ->
            after == all

        Working first rest ->
            Protocol.op phase == Just (Execute first) && after == rest

        _ ->
            True


{-| It ends as committed exactly when SQLite did a commit and the transaction is over.
-}
committedMeansCommitted : Phase String -> Reply -> Bool
committedMeansCommitted phase reply =
    let
        committed =
            case Protocol.next reply phase of
                Ended Committed ->
                    True

                _ ->
                    False
    in
    case phase of
        Committing ->
            committed == (reply.problem == Nothing && not reply.open)

        Ended Committed ->
            committed

        _ ->
            not committed
