module Html exposing (Attribute, Html, a, attribute, button, form, h1, input, li, p, text, toString, ul)

{-| Pages written as HTML text. Every text and attribute is escaped, and there is no way to add markup that is not.
-}


type Html
    = Html String


type Attribute
    = Attribute String


text : String -> Html
text value =
    Html (escape value)


attribute : String -> String -> Attribute
attribute name value =
    Attribute (" " ++ name ++ "=\"" ++ escape value ++ "\"")


node : String -> List Attribute -> List Html -> Html
node name attributes children =
    Html ("<" ++ name ++ String.concat (List.map (\(Attribute value) -> value) attributes) ++ ">" ++ inside children ++ "</" ++ name ++ ">")


h1 : String -> Html
h1 title =
    node "h1" [] [ text title ]


p : List Html -> Html
p =
    node "p" []


ul : List Html -> Html
ul =
    node "ul" []


li : List Html -> Html
li =
    node "li" []


a : String -> String -> Html
a link label =
    node "a" [ attribute "href" link ] [ text label ]


{-| A form that posts to a link.
-}
form : String -> List Html -> Html
form link =
    node "form" [ attribute "method" "post", attribute "action" link ]


input : String -> String -> Html
input name value =
    Html ("<input" ++ String.concat (List.map (\(Attribute item) -> item) [ attribute "name" name, attribute "value" value ]) ++ ">")


button : String -> Html
button label =
    node "button" [] [ text label ]


toString : String -> List Html -> String
toString title body =
    "<!doctype html><html lang=\"en\"><head><meta charset=\"utf-8\"><title>" ++ escape title ++ "</title></head><body>" ++ inside body ++ "</body></html>"


inside : List Html -> String
inside children =
    String.concat (List.map (\(Html value) -> value) children)


escape : String -> String
escape value =
    value
        |> String.replace "&" "&amp;"
        |> String.replace "<" "&lt;"
        |> String.replace ">" "&gt;"
        |> String.replace "\"" "&quot;"
        |> String.replace "'" "&#39;"
