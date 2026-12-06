module Music exposing (Track, credits, next, player, tracks)

{-| Background music: the tracks in public/music, played in random order.
-}

import Array exposing (Array)
import Html exposing (..)
import Html.Attributes exposing (..)
import Html.Events exposing (on)
import Json.Decode as Decode
import Json.Encode as Encode
import Random
import Url


type alias Track =
    { artist : String
    , title : String
    }


{-| All tracks are from <https://freetouse.com/music>. The files are named
"Artist - Title (freetouse.com).mp3".
-}
tracks : Array Track
tracks =
    Array.fromList
        [ { artist = "Aylex", title = "Meditation" }
        , { artist = "Epic Spectrum", title = "Aftermath" }
        , { artist = "Epic Spectrum", title = "Ascend" }
        , { artist = "Epic Spectrum", title = "Ethos" }
        , { artist = "Epic Spectrum", title = "Flowering" }
        , { artist = "Epic Spectrum", title = "Timeless" }
        , { artist = "Epic Spectrum", title = "Wayfarer" }
        , { artist = "Zambolino", title = "Blue Skies" }
        ]


url : Track -> String
url track =
    "/music/" ++ Url.percentEncode (track.artist ++ " - " ++ track.title ++ " (freetouse.com).mp3")


{-| A random track index, never the one that just played (when there's a choice)
-}
next : Maybe Int -> Random.Generator Int
next current =
    let
        count =
            Array.length tracks
    in
    case current of
        Just i ->
            if count > 1 then
                -- pick from the other tracks by skipping over the current one
                Random.int 0 (count - 2)
                    |> Random.map
                        (\j ->
                            if j >= i then
                                j + 1

                            else
                                j
                        )

            else
                Random.constant i

        Nothing ->
            Random.int 0 (count - 1)


{-| The audio element. It's only added once the player has clicked or pressed a
key, because browsers block autoplaying sound before that.
-}
player : { track : Maybe Int, muted : Bool, ended : msg } -> Html msg
player config =
    case config.track |> Maybe.andThen (\i -> Array.get i tracks) of
        Just track ->
            audio
                [ src (url track)
                , autoplay True
                , property "volume" (Encode.float volume)
                , property "muted" (Encode.bool config.muted)
                , on "ended" (Decode.succeed config.ended)
                ]
                []

        Nothing ->
            text ""


volume : Float
volume =
    0.3


{-| The attribution list
-}
credits : Html msg
credits =
    div [ class "credits" ]
        [ h2 [] [ text "Music" ]
        , ul []
            (tracks
                |> Array.toList
                |> List.map
                    (\track ->
                        li []
                            [ text ("Music track: " ++ track.title ++ " by " ++ track.artist)
                            , br [] []
                            , text "Source: "
                            , a [ href "https://freetouse.com/music", target "_blank", rel "noopener" ]
                                [ text "https://freetouse.com/music" ]
                            ]
                    )
            )
        ]
