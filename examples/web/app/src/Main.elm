module Main exposing (main)

import Html exposing (Html)
import Path exposing (Path)
import Sqlite
import Task exposing (Task)
import Web


main : Web.WebApp
main =
    Web.serve routes


routes : List Web.Route
routes =
    [ Web.get Path.top listCustomers
    , Web.get customer showCustomer
    , Web.get note showNote
    , Web.post customer renameCustomer
    ]



-- PATHS


customer : Path (Int -> a) a
customer =
    Path.s "customers" |> Path.slash Path.int


note : Path (Int -> String -> a) a
note =
    customer |> Path.slash (Path.s "notes") |> Path.slash Path.string



-- PAGES


listCustomers : Task Web.Problem Web.Response
listCustomers =
    Sqlite.query Web.problem "select id, name from customer order by id" []
        |> Task.map
            (\rows ->
                Web.page "Customers"
                    [ Html.h1 "Customers"
                    , Html.ul (List.filterMap (customerOf >> Maybe.map customerLink) rows)
                    ]
            )


showCustomer : Int -> Task Web.Problem Web.Response
showCustomer id =
    findCustomer id
        |> Task.map
            (\{ name } ->
                Web.page name
                    [ Html.h1 name
                    , Html.form (Path.link customer id) [ Html.input "name" name, Html.button "Rename" ]
                    , Html.p [ Html.a (Path.link note id "first/visit") "First visit" ]
                    ]
            )


showNote : Int -> String -> Task Web.Problem Web.Response
showNote id title =
    findCustomer id
        |> Task.map (\{ name } -> Web.page title [ Html.h1 (title ++ " - " ++ name) ])


renameCustomer : Web.Form -> Int -> Task Web.Problem Web.Response
renameCustomer form id =
    Sqlite.change Web.problem "update customer set name = ?1 where id = ?2" [ Sqlite.text (Web.field "name" form), Sqlite.int id ]
        |> Task.andThen
            (\changed ->
                if changed == 1 then
                    Task.succeed (Web.redirect (Path.link customer id))

                else
                    Task.fail Web.notFound
            )



-- CUSTOMERS


type alias Customer =
    { id : Int, name : String }


findCustomer : Int -> Task Web.Problem Customer
findCustomer id =
    Sqlite.query Web.problem "select id, name from customer where id = ?1" [ Sqlite.int id ]
        |> Task.andThen
            (\rows ->
                case List.filterMap customerOf rows of
                    found :: _ ->
                        Task.succeed found

                    [] ->
                        Task.fail Web.notFound
            )


customerOf : List Sqlite.Value -> Maybe Customer
customerOf row =
    case row of
        [ id, name ] ->
            Maybe.map2 Customer (Sqlite.asInt id) (Sqlite.asText name)

        _ ->
            Nothing


customerLink : Customer -> Html
customerLink { id, name } =
    Html.li [ Html.a (Path.link customer id) name ]
