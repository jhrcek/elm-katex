module Main exposing (main)

import Browser
import Html exposing (..)
import Html.Attributes exposing (attribute, checked, name, type_)
import Html.Events exposing (onClick)


type alias Model =
    { n : Int
    , k : Int
    , displayMode : Bool
    }


type Field
    = N
    | K


type Msg
    = Inc Field
    | Dec Field
    | SetDisplayMode Bool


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

        SetDisplayMode v ->
            { m | displayMode = v }


tex : Bool -> String -> Html msg
tex display formula =
    node "math-tex"
        [ attribute "formula" formula
        , attribute "display-mode"
            (if display then
                "true"

             else
                "false"
            )
        ]
        []


row : String -> Int -> Field -> Html Msg
row label val field =
    div []
        [ button [ onClick (Dec field) ] [ text "−" ]
        , text (" " ++ label ++ "=" ++ String.fromInt val ++ " ")
        , button [ onClick (Inc field) ] [ text "+" ]
        ]


radio : String -> Bool -> Msg -> Html Msg
radio label isChecked msg_ =
    Html.label []
        [ input
            [ type_ "radio"
            , name "display-mode"
            , checked isChecked
            , onClick msg_
            ]
            []
        , text (" " ++ label)
        ]


view : Model -> Html Msg
view { n, k, displayMode } =
    div []
        [ row "n" n N
        , row "k" k K
        , div []
            [ radio "inline" (not displayMode) (SetDisplayMode False)
            , text " "
            , radio "block" displayMode (SetDisplayMode True)
            ]
        , hr [] []
        , p []
            [ text "The binomial coefficient is "
            , tex displayMode
                ("\\binom{" ++ String.fromInt n ++ "}{" ++ String.fromInt k ++ "}")
            , text "."
            ]
        ]


main : Program () Model Msg
main =
    Browser.sandbox
        { init =
            { n = 5
            , k = 2
            , displayMode = False
            }
        , update = update
        , view = view
        }
