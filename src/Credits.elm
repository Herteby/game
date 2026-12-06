module Credits exposing (view)

{-| The credits page: music, sounds and graphics made by others
-}

import Array
import Html exposing (..)
import Html.Attributes exposing (..)
import Music


view : Html msg
view =
    div [ class "credits" ]
        [ h2 [] [ text "Music" ]
        , ul []
            (Music.tracks
                |> Array.toList
                |> List.map
                    (\track ->
                        li []
                            [ text ("Music track: " ++ track.title ++ " by " ++ track.artist)
                            , br [] []
                            , text "Source: "
                            , link "https://freetouse.com/music"
                            ]
                    )
            )
        , h2 [] [ text "Sounds" ]
        , ul []
            [ li []
                [ text "Free Footsteps Sound Effects by mayragandra"
                , br [] []
                , link "https://mayragandra.itch.io/free-footsteps-sound-effects"
                ]
            ]
        , h2 [] [ text "Graphics" ]
        , ul []
            [ li []
                [ text "Time Fantasy sprites and tilesets by Jason Perry"
                , br [] []
                , link "https://timefantasy.net"
                ]
            ]
        ]


link : String -> Html msg
link url =
    a [ href url, target "_blank", rel "noopener" ] [ text url ]
