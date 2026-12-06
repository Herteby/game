module Object exposing (..)

import Playground exposing (Shape)
import Playground.Extra as Playground
import Random exposing (Generator)
import Terrain exposing (Environment, Terrain(..))


type Object
    = Tree TreeColor TreeVariant
    | Conifer ConiferSnow ConiferVariant
    | DeadTree DeadTreeVariant
    | Shell Int
    | Flower FlowerColor FlowerVariant


type FlowerColor
    = FlowerRed
    | FlowerYellow
    | FlowerBlue
    | FlowerPurple
    | FlowerPink


type FlowerVariant
    = F1
    | F2
    | F3
    | F4


type TreeVariant
    = T1
    | T2
    | T3
    | T4


type TreeColor
    = Green
    | Yellow
    | Orange


type ConiferVariant
    = C1
    | C2
    | C3
    | C4
    | C5


type DeadTreeVariant
    = D1
    | D2
    | D3
    | D4
    | D5


type ConiferSnow
    = NoSnow
    | WithSnow


generator : Terrain -> Environment -> Generator (Maybe Object)
generator terrain ({ height, humidity, temp, foliage, x, y } as env) =
    let
        grassStuff =
            if
                (height > 0.14)
                    && (foliage > 0.3)
                    && (modBy 6 (x + y) == 0)
                    && (modBy 3 y == 0)
            then
                if temp < 0 then
                    Random.uniform C1 [ C2, C3, C4, C5 ]
                        |> Random.map (Conifer NoSnow >> Just)

                else if humidity < -0.3 then
                    percent
                        [ ( 25
                          , Random.uniform D1 [ D2, D3, D4, D5 ]
                                |> Random.map DeadTree
                          )
                        ]

                else if humidity < -0.2 then
                    percent
                        [ ( 25
                          , Random.uniform D1 [ D2, D3, D4, D5 ]
                                |> Random.map DeadTree
                          )
                        , ( 25, randomTree env )
                        ]

                else if temp < 0.1 then
                    Random.uniform (randomTree env)
                        [ Random.uniform C1 [ C2, C3, C4, C5 ]
                            |> Random.map (Conifer NoSnow)
                        ]
                        |> Random.andThen (Random.map Just)

                else
                    Random.map Just <| randomTree env

            else if foliage < -0.4 && modBy 2 x == 0 && modBy 2 y == 0 then
                percent
                    [ ( 30, randomFlower env ) ]

            else
                none
    in
    case terrain of
        Water ->
            none

        Beach ->
            if height < 0.03 then
                percent
                    [ ( 10, Random.int 0 27 |> Random.map Shell ) ]

            else
                none

        GravelBeach ->
            none

        Dirt ->
            none

        DirtDark ->
            none

        Grass ->
            grassStuff

        GrassDark ->
            grassStuff

        GrassDry ->
            grassStuff

        Snow ->
            if
                (height > 0.14)
                    && (foliage > 0.3)
                    && (modBy 5 (x + y) == 0)
                    && (modBy 3 y == 0)
            then
                Random.uniform C1 [ C2, C3, C4, C5 ]
                    |> Random.map (Conifer WithSnow >> Just)

            else
                none

        Volcanic ->
            none

        Magma ->
            none

        Pond ->
            none


randomTree : Environment -> Generator Object
randomTree { temp } =
    Random.map2 Tree
        (if temp > 0.3 then
            Random.constant Green

         else if temp > 0.2 then
            Random.uniform Green [ Yellow ]

         else if temp > 0.1 then
            Random.uniform Yellow [ Orange ]

         else
            Random.constant Orange
        )
        (Random.uniform T1 [ T2, T3, T4 ])


randomFlower : Environment -> Generator Object
randomFlower { temp, humidity, volcanism, x, y } =
    let
        color =
            case ( temp > 0, humidity > 0, volcanism > 0 ) of
                ( True, True, _ ) ->
                    FlowerRed

                ( True, False, _ ) ->
                    FlowerYellow

                ( False, False, _ ) ->
                    FlowerBlue

                ( False, True, True ) ->
                    FlowerPurple

                ( False, True, False ) ->
                    FlowerPink
    in
    Random.map (Flower color) (Random.uniform F1 [ F2, F3, F4 ])


percent : List ( Float, Generator a ) -> Generator (Maybe a)
percent l =
    let
        total =
            l |> List.map Tuple.first |> List.sum
    in
    Random.weighted ( 100 - total, none )
        (List.map (Tuple.mapSecond (Random.map Just)) l)
        |> Random.andThen identity


none : Generator (Maybe a)
none =
    Random.constant Nothing


isObstacle : Object -> Bool
isObstacle object =
    case object of
        Tree _ _ ->
            True

        Conifer _ _ ->
            True

        DeadTree _ ->
            True

        Shell _ ->
            False

        Flower _ _ ->
            False


{-| Objects lying on the ground, always drawn beneath characters
-}
isFlat : Object -> Bool
isFlat object =
    case object of
        Shell _ ->
            True

        Flower _ _ ->
            True

        _ ->
            False


{-| `frame` is the wind animation frame (0-3), see Terrain.windFrame
-}
render : Int -> Object -> Shape
render frame object =
    case object of
        Tree color variant ->
            renderTree frame color variant

        Conifer variant snow ->
            renderConifer frame variant snow

        DeadTree variant ->
            renderDeadTree variant

        Shell variant ->
            renderShell variant

        Flower color variant ->
            renderFlower frame color variant


renderTree : Int -> TreeColor -> TreeVariant -> Shape
renderTree frame color variant =
    let
        row =
            case color of
                Green ->
                    0

                Yellow ->
                    1

                Orange ->
                    2

        column =
            case variant of
                T1 ->
                    0

                T2 ->
                    1

                T3 ->
                    2

                T4 ->
                    3
    in
    -- 5 trees per row, 3 colors, 4 wind frames stacked vertically
    Playground.tile 96 128 "/objects/treesAnimated.png" ((frame * 3 + row) * 5 + column)
        |> Playground.moveUp (3 * 16)


renderConifer : Int -> ConiferSnow -> ConiferVariant -> Shape
renderConifer frame snow variant =
    let
        row =
            case snow of
                NoSnow ->
                    0

                WithSnow ->
                    1

        column =
            case variant of
                C1 ->
                    0

                C2 ->
                    1

                C3 ->
                    2

                C4 ->
                    3

                C5 ->
                    4
    in
    -- 5 conifers per row, with/without snow, 4 wind frames stacked vertically
    Playground.tile 96 160 "/objects/conifersAnimated.png" ((frame * 2 + row) * 5 + column)
        |> Playground.moveUp (4 * 16)


renderDeadTree : DeadTreeVariant -> Shape
renderDeadTree variant =
    Playground.tile 96
        128
        "/objects/deadTrees.png"
        (case variant of
            D1 ->
                0

            D2 ->
                1

            D3 ->
                2

            D4 ->
                3

            D5 ->
                4
        )
        |> Playground.moveUp (3 * 16)


renderShell : Int -> Shape
renderShell variant =
    Playground.tile 32 32 "/objects/shells.png" variant
        |> Playground.scale 0.5


renderFlower : Int -> FlowerColor -> FlowerVariant -> Shape
renderFlower frame color variant =
    let
        row =
            case color of
                FlowerRed ->
                    0

                FlowerYellow ->
                    1

                FlowerBlue ->
                    2

                FlowerPurple ->
                    3

                FlowerPink ->
                    4

        column =
            case variant of
                F1 ->
                    0

                F2 ->
                    1

                F3 ->
                    2

                F4 ->
                    3
    in
    -- flowersAnimated.png (tools/animate.py) has the 4 wind frames stacked vertically
    Playground.tile 32 32 "/objects/flowersAnimated.png" ((frame * 5 + row) * 4 + column)
