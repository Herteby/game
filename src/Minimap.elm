module Minimap exposing (..)

import AltMath.Vector2 exposing (Vec2)
import Array
import Chunk exposing (Chunk, Request(..))
import Dict exposing (Dict)
import Html exposing (Html, div, img)
import Html.Attributes exposing (class, src, style)
import Html.Keyed
import List.Extra as List
import Maybe.Extra as Maybe
import Object exposing (Object(..), TreeColor(..))
import Png
import Terrain exposing (Terrain(..))


{-| The map, one pixel per tile, centered on the player, with a 2x2 yellow
marker with a black border for every player (including ourselves) and a green one
for every animal. Used both as
the full screen map and as the small one in the corner. It's HTML rather than part
of the WebGL scene, so the box clips the chunk images, and every position is
rounded to whole pixels so the map and markers stay sharp. Unloaded chunks are
left transparent.
-}
view : { width : Int, height : Int, fullscreen : Bool } -> Vec2 -> List Vec2 -> List Vec2 -> Dict ( Int, Int ) (Request Chunk) -> Html msg
view box center players animals chunks =
    let
        px n =
            String.fromInt n ++ "px"

        toMap coords =
            ( round (coords.x / tileSize), round (coords.y / tileSize) )

        ( cx, cy ) =
            toMap center

        -- position inside the box of a map pixel (y points up on the map)
        pos ( x, y ) =
            [ style "left" (px (box.width // 2 + x - cx))
            , style "top" (px (box.height // 2 - y + cy))
            ]

        terrain =
            chunks
                |> Dict.toList
                |> List.filterMap
                    (\( ( x, y ), chunk ) ->
                        case chunk of
                            Pending ->
                                Nothing

                            Done chunk_ ->
                                -- a chunk image is centered on (x * 64, y * 64)
                                Just
                                    ( String.fromInt x ++ "," ++ String.fromInt y
                                    , img (src chunk_.minimap :: pos ( x * 64 - 32, y * 64 + 32 )) []
                                    )
                    )

        marker name i coords =
            ( name ++ String.fromInt i, div (class name :: pos (toMap coords)) [] )

        -- all borders first, so overlapping markers don't cover each other's color,
        -- and players over animals
        markers =
            List.indexedMap (marker "markerBorder") (animals ++ players)
                ++ List.indexedMap (marker "marker animal") animals
                ++ List.indexedMap (marker "marker") players
    in
    Html.Keyed.node "div"
        [ class
            (if box.fullscreen then
                "map fullscreen"

             else
                "map corner"
            )
        , style "width" (px box.width)
        , style "height" (px box.height)
        ]
        (terrain ++ markers)


{-| Width and height of the corner map in pixels
-}
cornerSize : Int
cornerSize =
    160


{-| World pixels per tile, and so per map pixel
-}
tileSize : Float
tileSize =
    16


{-| The map image of a chunk, from its terrain and objects (both with the one
tile border, indexed [x][y]). Trees show as 3x3 squares in their own color, and
thanks to the border, trees just outside the chunk reach into its edge pixels.
-}
chunkImage : List (List Terrain) -> List (List (Maybe Object)) -> String
chunkImage terrain objects =
    let
        treeColors =
            objects
                |> List.map (List.map (Maybe.andThen objectColor) >> Array.fromList)
                |> Array.fromList

        treeAt x y =
            Array.get x treeColors
                |> Maybe.andThen (Array.get y)
                |> Maybe.andThen identity

        -- the tree on this tile first, then the ones around it
        treeNear x y =
            treeAt x y
                |> Maybe.orElseLazy
                    (\() ->
                        [ ( -1, -1 ), ( 0, -1 ), ( 1, -1 ), ( -1, 0 ), ( 1, 0 ), ( -1, 1 ), ( 0, 1 ), ( 1, 1 ) ]
                            |> List.filterMap (\( dx, dy ) -> treeAt (x + dx) (y + dy))
                            |> List.head
                    )
    in
    terrain
        |> List.indexedMap
            (\x ->
                List.indexedMap
                    (\y t ->
                        treeNear x y
                            |> Maybe.withDefault (tileColor t)
                    )
            )
        -- rows from the top
        |> List.transpose
        |> List.drop 1
        |> List.take 64
        |> List.map (List.drop 1 >> List.take 64)
        |> List.reverse
        |> Png.rgb


{-| Map colors of the objects worth showing (sampled from the sprites)
-}
objectColor : Object -> Maybe Int
objectColor object =
    case object of
        Tree Green _ ->
            Just 0x225E10FF

        Tree Yellow _ ->
            Just 0x816E00FF

        Tree Orange _ ->
            Just 0xB35100FF

        Conifer _ _ ->
            Just 0x0C2D2BFF

        DeadTree _ ->
            Just 0x3A2912FF

        Shell _ ->
            Nothing

        Flower _ _ ->
            Nothing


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
