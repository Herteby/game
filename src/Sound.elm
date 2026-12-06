port module Sound exposing (footstep, getMuted, loadedMuted, setMuted)

{-| Sound effects, played by elm-pkg-js/sound.js with the Web Audio API (one
audio element per sound would be too slow, and phones block those).
-}

import Terrain exposing (Terrain(..))


port playSound : { url : String, volume : Float } -> Cmd msg


{-| Also saved, so the player stays muted after a reload
-}
port setMuted : Bool -> Cmd msg


{-| Asks for the saved mute setting, which comes back through `loadedMuted`
-}
port getMuted : () -> Cmd msg


port loadedMuted : (Bool -> msg) -> Sub msg


{-| A footstep on the given terrain. `step` counts the player's steps and picks
which of the 5 variations to play, so the same one doesn't repeat.
-}
footstep : Int -> Terrain -> Cmd msg
footstep step terrain =
    case surface terrain of
        Just name ->
            playSound
                { url = "/sounds/footstep_" ++ name ++ "_00" ++ String.fromInt (modBy 5 (step * 2)) ++ ".mp3"
                , volume = 0.5
                }

        Nothing ->
            Cmd.none


{-| Which footstep sounds to use. There are no sand or dirt sounds yet, so those
use grass.
-}
surface : Terrain -> Maybe String
surface terrain =
    case terrain of
        Grass ->
            Just "grass"

        GrassDark ->
            Just "grass"

        GrassDry ->
            Just "grass"

        Pond ->
            Just "grass"

        Beach ->
            Just "grass"

        GravelBeach ->
            Just "concrete"

        Dirt ->
            Just "grass"

        DirtDark ->
            Just "grass"

        Snow ->
            Just "snow"

        Volcanic ->
            Just "concrete"

        Water ->
            Nothing

        Magma ->
            Nothing
