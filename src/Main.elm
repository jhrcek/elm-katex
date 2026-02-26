module Main exposing (main)

import Browser
import Html exposing (..)
import Html.Attributes exposing (attribute)
import Html.Events exposing (onClick)


type alias Model =
    { n : Int, k : Int }


type Field
    = N
    | K


type Msg
    = Inc Field
    | Dec Field


update : Msg -> Model -> Model
update msg m =
    case msg of
        Inc N ->
            { m | n = m.n + 1 }

        Dec N ->
            { m | n = m.n - 1 }

        Inc K ->
            { m | k = m.k + 1 }

        Dec K ->
            { m | k = m.k - 1 }


tex : String -> Html msg
tex formula =
    node "math-tex" [ attribute "formula" formula ] []


row : String -> Int -> Field -> Html Msg
row label val field =
    div []
        [ button [ onClick (Dec field) ] [ text "−" ]
        , text (" " ++ label ++ "=" ++ String.fromInt val ++ " ")
        , button [ onClick (Inc field) ] [ text "+" ]
        ]


view : Model -> Html Msg
view { n, k } =
    div []
        [ h2 [] [ tex ("\\binom{" ++ String.fromInt n ++ "}{" ++ String.fromInt k ++ "}") ]
        , row "n" n N
        , row "k" k K
        ]


main : Program () Model Msg
main =
    Browser.sandbox
        { init = { n = 5, k = 2 }
        , update = update
        , view = view
        }
