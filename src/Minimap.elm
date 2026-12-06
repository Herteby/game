module Minimap exposing (..)

import AltMath.Vector2 exposing (Vec2)
import Chunk exposing (Chunk, Request(..))
import Dict exposing (Dict)
import Png
import Matrix exposing (Matrix)
import Playground
import Terrain exposing (Terrain(..))


{-| The map, one pixel per tile, centered on the player, with a 2x2 yellow
marker with a black border for every player (including ourselves). Everything is
snapped to the screen's pixel grid so the map and markers stay sharp.
-}
render : Playground.Screen -> Vec2 -> List Vec2 -> Dict ( Int, Int ) (Request Chunk) -> Playground.Shape
render screen center players chunks =
    let
        -- (0, 0) is the screen center, which is a pixel corner when the size is even
        -- and a pixel center when it is odd
        snap size =
            if modBy 2 (round size) == 0 then
                0

            else
                0.5

        toMap coords =
            ( toFloat (round (coords.x / tileSize)), toFloat (round (coords.y / tileSize)) )

        ( cx, cy ) =
            toMap center

        -- shift from map pixels to screen position (the renderer misplaces shapes
        -- inside a moved group, so every shape gets its final position directly)
        ( ox, oy ) =
            ( snap screen.width - cx, snap screen.height - cy )

        terrain =
            chunks
                |> Dict.toList
                |> List.filterMap
                    (\( ( x, y ), chunk ) ->
                        case chunk of
                            Pending ->
                                Nothing

                            Done chunk_ ->
                                Playground.image 64 64 chunk_.minimap
                                    |> Playground.move
                                        (toFloat x * 64 + ox)
                                        (toFloat y * 64 + oy)
                                    |> Playground.fade 0.8
                                    |> Just
                    )

        -- even sized squares centered on a pixel corner, so they cover whole pixels
        marker color size coords =
            let
                ( x, y ) =
                    toMap coords
            in
            Playground.square color size
                |> Playground.move (x + ox) (y + oy)

        -- all borders first, so overlapping markers don't cover each other's yellow
        borders =
            List.map (marker Playground.black 4) players

        markers =
            List.map (marker Playground.yellow 2) players
    in
    Playground.group (terrain ++ borders ++ markers)


{-| World pixels per tile, and so per map pixel
-}
tileSize : Float
tileSize =
    16


chunkImage : Matrix Terrain -> String
chunkImage =
    Matrix.map tileColor
        >> Matrix.transpose
        >> Matrix.toLists
        >> List.drop 1
        >> List.take 64
        >> List.map (List.drop 1 >> List.take 64)
        >> List.reverse
        >> Png.rgb


tileColor : Terrain -> number
tileColor t =
    case t of
        Water ->
            0x0F3C6CFF

        Beach ->
            0xF7D2A0FF

        GravelBeach ->
            0x96938DFF

        Dirt ->
            0xBE9052FF

        DirtDark ->
            0x784730FF

        Grass ->
            0x2F8136FF

        GrassDark ->
            0x004337FF

        GrassDry ->
            0x914E2FFF

        Snow ->
            0xE8EEF4FF

        Volcanic ->
            0x554C51FF

        Magma ->
            0xFF6A40FF

        Pond ->
            0x487784FF
