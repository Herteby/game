module World exposing (..)

import AltMath.Vector2 exposing (Vec2)
import Chunk exposing (Chunk, Request(..))
import Dict exposing (Dict)
import Png
import List.Extra as List
import Matrix exposing (Matrix)
import Maybe.Extra as Maybe
import Minimap
import Object exposing (Object)
import Playground
import Random exposing (Seed)
import Simplex exposing (PermutationTable)
import Terrain exposing (..)


chunkSize =
    64


generateChunk : Int -> Int -> Chunk
generateChunk x y =
    let
        -- the chunk plus a one tile border on each side, for the edge tiles
        size =
            chunkSize + 2

        -- note: Matrix indices are 1-based
        matrix =
            Matrix.initialize size
                size
                (\( i, j ) -> cellFromCoords (x * chunkSize + i - 1) (y * chunkSize + j - 1))

        matrix2 =
            Matrix.map Tuple.first matrix

        present =
            Matrix.toList matrix2

        cells =
            neighborhoods matrix

        objects =
            List.range 0 (size - 1)
                |> List.map
                    (\i ->
                        List.range 0 (size - 1)
                            |> List.map
                                (\j ->
                                    Matrix.get (i + 1) (j + 1) matrix
                                        |> Maybe.andThen
                                            (\( t, env ) ->
                                                Random.step (Object.generator t env) env.seed
                                                    |> Tuple.first
                                            )
                                )
                    )
    in
    { textures =
        Terrain.list
            |> List.filter (\t -> t == Beach || List.member t present)
            |> List.map (\t -> ( t, tilemap cells t ))
    , terrain = matrix2
    , objects = objects
    , minimap = Minimap.chunkImage (Matrix.toLists matrix2) objects
    }


{-| The part of the world that is on screen, in world coordinates
-}
type alias View =
    { left : Float, right : Float, bottom : Float, top : Float }


{-| How far object sprites reach from their base: trees are 96px wide and reach
144px up (conifers) and 16px down.
-}
objectReach : { side : Float, up : Float, down : Float }
objectReach =
    { side = 48, up = 144, down = 16 }


{-| Whether anything in chunk (cx, cy) can be on screen
-}
chunkVisible : View -> ( Int, Int ) -> Bool
chunkVisible view ( cx, cy ) =
    let
        size =
            chunkSize * tileSize

        ( x, y ) =
            ( toFloat cx * size, toFloat cy * size )
    in
    -- objects stick out above the chunk by `up` and below it by `down`
    (x + size / 2 + objectReach.side > view.left)
        && (x - size / 2 - objectReach.side < view.right)
        && (y + size / 2 + objectReach.up > view.bottom)
        && (y - size / 2 - objectReach.down < view.top)


{-| Render a chunk at its place in the world. Returns the ground (terrain plus flat
objects like flowers, always beneath characters) and the upright objects paired
with the y coordinate of their base, so they can be depth-sorted with characters.
Only objects that can be on screen are rendered.
-}
renderChunk : Int -> View -> ( Int, Int ) -> Chunk -> ( List Playground.Shape, List ( Float, Playground.Shape ) )
renderChunk now view ( cx, cy ) chunk =
    let
        size =
            chunkSize * tileSize

        -- world position of object (0, 0)
        ( ox, oy ) =
            ( toFloat cx * size - size / 2, toFloat cy * size - size / 2 )

        -- Index range of objects that can reach the screen. Indices 64 and 65
        -- duplicate the first two of the next chunk, so skip them.
        firstX =
            max 0 (ceiling ((view.left - objectReach.side - ox) / tileSize))

        lastX =
            min (chunkSize - 1) (floor ((view.right + objectReach.side - ox) / tileSize))

        firstY =
            max 0 (ceiling ((view.bottom - objectReach.up - oy) / tileSize))

        lastY =
            min (chunkSize - 1) (floor ((view.top + objectReach.down - oy) / tileSize))

        addObject x y maybeObject (( ground, standing ) as acc) =
            case maybeObject of
                Nothing ->
                    acc

                Just object ->
                    let
                        ( wx, wy ) =
                            ( ox + toFloat x * tileSize, oy + toFloat y * tileSize )

                        frame =
                            Terrain.windFrame now (toFloat x * tileSize) (toFloat y * tileSize)

                        shape =
                            Object.render frame object |> Playground.move wx wy
                    in
                    if Object.isFlat object then
                        ( shape :: ground, standing )

                    else
                        ( ground, ( wy, shape ) :: standing )

        addColumn x column acc =
            column
                |> List.drop firstY
                |> List.take (lastY - firstY + 1)
                |> foldlIndexed firstY
                    (addObject x)
                    acc

        ( flat, upright ) =
            chunk.objects
                |> List.drop firstX
                |> List.take (lastX - firstX + 1)
                |> foldlIndexed firstX addColumn ( [], [] )

        terrain =
            List.map (Terrain.render now >> Playground.move (ox + size / 2) (oy + size / 2)) chunk.textures
    in
    ( terrain ++ flat, upright )


foldlIndexed : Int -> (Int -> a -> b -> b) -> b -> List a -> b
foldlIndexed i fn acc list =
    case list of
        [] ->
            acc

        x :: rest ->
            foldlIndexed (i + 1) fn (fn i x acc) rest


{-| Drop the terrain layers that have no tiles in this chunk. Each layer is drawn
as a full-chunk quad, so empty ones are pure overdraw.
-}
dropEmptyLayers : Chunk -> Chunk
dropEmptyLayers chunk =
    let
        present =
            Matrix.toList chunk.terrain
    in
    { chunk
        | textures =
            -- a layer only has tiles next to its own terrain, except beach, which is drawn under all land
            List.filter (\( t, _ ) -> t == Beach || List.member t present) chunk.textures
    }


{-| Looks up a chunk by its coordinates. The frontend only has the chunks it has
loaded (see `loaded`), the backend has all the generated ones.
-}
type alias GetChunk =
    ( Int, Int ) -> Maybe Chunk


{-| The frontend's loaded chunks
-}
loaded : Dict ( Int, Int ) (Request Chunk) -> GetChunk
loaded chunks coords =
    case Dict.get coords chunks of
        Just (Done chunk) ->
            Just chunk

        _ ->
            Nothing


{-| Whether a world position is impassable: water, lava, or the trunk tile of a tree.
Missing chunks are never blocked.
-}
blocked : GetChunk -> Vec2 -> Bool
blocked chunks coords =
    let
        isLiquid =
            case terrainAt chunks coords of
                Just Water ->
                    True

                Just Magma ->
                    True

                _ ->
                    False

        -- object k is drawn centered at k*16
        isTrunk =
            locate chunks coords
                |> Maybe.andThen
                    (\( chunk, ( lx, ly ) ) ->
                        chunk.objects
                            |> List.getAt (round (lx / tileSize))
                            |> Maybe.andThen (List.getAt (round (ly / tileSize)))
                            |> Maybe.join
                    )
                |> Maybe.map Object.isObstacle
                |> Maybe.withDefault False
    in
    isLiquid || isTrunk


{-| The terrain at a world position, if its chunk is there
-}
terrainAt : GetChunk -> Vec2 -> Maybe Terrain
terrainAt chunks coords =
    locate chunks coords
        |> Maybe.andThen
            (\( chunk, ( lx, ly ) ) ->
                -- terrain tile i is drawn at [i*16, i*16+16) from matrix index i+2
                Matrix.get (floor (lx / tileSize) + 2) (floor (ly / tileSize) + 2) chunk.terrain
            )


{-| The chunk a world position is in, and the position within it (0 at its
bottom-left corner)
-}
locate : GetChunk -> Vec2 -> Maybe ( Chunk, ( Float, Float ) )
locate getChunk ({ x, y } as coords) =
    let
        size =
            chunkSize * tileSize

        ( cx, cy ) =
            chunkAt coords
    in
    getChunk ( cx, cy )
        |> Maybe.map (\chunk -> ( chunk, ( x + size / 2 - toFloat cx * size, y + size / 2 - toFloat cy * size ) ))


{-| The chunks a player has loaded: the four it is between, plus a ring around
them for the minimap. The four nearest come first, so they're requested first.
-}
chunksAround : Vec2 -> List ( Int, Int )
chunksAround { x, y } =
    let
        size =
            chunkSize * tileSize

        ( cx, cy ) =
            ( round (x / size - 0.5), round (y / size - 0.5) )
    in
    ([ ( 0, 0 ), ( 1, 0 ), ( 0, 1 ), ( 1, 1 ) ]
        ++ (List.range -1 2
                |> List.concatMap (\dx -> List.range -1 2 |> List.map (Tuple.pair dx))
                |> List.filter (\( dx, dy ) -> dx < 0 || dx > 1 || dy < 0 || dy > 1)
           )
    )
        |> List.map (\( dx, dy ) -> ( cx + dx, cy + dy ))


{-| The coordinates of the chunk a world position is in. Chunk (cx, cy) is
centered on (cx, cy) * chunkSize * tileSize.
-}
chunkAt : Vec2 -> ( Int, Int )
chunkAt { x, y } =
    let
        size =
            chunkSize * tileSize
    in
    ( floor ((x + size / 2) / size), floor ((y + size / 2) / size) )


permTable : PermutationTable
permTable =
    Simplex.permutationTableFromInt 42


permTable2 : PermutationTable
permTable2 =
    Simplex.permutationTableFromInt 420


{-| Generate the terrain and environment at a tile. To save time, noise layers that
can't affect the result are left at 0: water only needs the height, and only
grass and snow use the foliage.
-}
cellFromCoords : Int -> Int -> ( Terrain, Environment )
cellFromCoords x y =
    let
        ( fx, fy ) =
            ( toFloat x, toFloat y )

        height =
            Simplex.fractal2d { steps = 8, stepSize = 2, persistence = 2, scale = 4 } permTable fx fy + 0.2

        seed =
            Random.initialSeed (x * chunkSize * chunkSize + y)
    in
    if height < 0 then
        ( Water
        , { height = height, temp = 0, smoothTemp = 0, humidity = 0, foliage = 0, volcanism = 0, seed = seed, x = x, y = y }
        )

    else
        let
            -- The temperature is this plus a finer layer of noise. Together they
            -- equal fractal2d { steps = 5, stepSize = 4, persistence = 2, scale = 10 }
            -- (steps 2-5 of it weigh 30/31), but this smooth part is also kept on
            -- its own, for edges that shouldn't be ragged.
            smoothTemp =
                Simplex.fractal2d { steps = 4, stepSize = 4, persistence = 2, scale = 40 } permTable2 fx fy

            env =
                { height = height
                , temp = (30 * smoothTemp + Simplex.noise2d permTable2 (fx / 10) (fy / 10)) / 31
                , smoothTemp = smoothTemp
                , humidity = Simplex.fractal2d { steps = 5, stepSize = 4, persistence = 2, scale = 10 } permTable fx fy
                , foliage = 0
                , volcanism = volcanismAt x y
                , seed = seed
                , x = x
                , y = y
                }

            terrain =
                separateFromVolcanic env (generate env)
        in
        ( terrain
        , case terrain of
            Grass ->
                withFoliage env

            GrassDark ->
                withFoliage env

            GrassDry ->
                withFoliage env

            Snow ->
                withFoliage env

            _ ->
                env
        )


volcanismAt : Int -> Int -> Float
volcanismAt x y =
    Simplex.fractal2d { steps = 6, stepSize = 4, persistence = 2, scale = 2 } permTable2 (toFloat x) (toFloat y)


{-| Grass never touches volcanic ground: grass next to it (diagonals too) turns
into dark dirt. The dark dirt band in `Terrain.generate` alone can be thinner
than a tile where the volcanism changes quickly.
-}
separateFromVolcanic : Environment -> Terrain -> Terrain
separateFromVolcanic env terrain =
    let
        isGrass =
            case terrain of
                Grass ->
                    True

                GrassDark ->
                    True

                GrassDry ->
                    True

                Pond ->
                    True

                _ ->
                    False

        nearVolcanic () =
            List.any
                (\( dx, dy ) -> volcanismAt (env.x + dx) (env.y + dy) > Terrain.volcanicThreshold)
                [ ( -1, -1 ), ( 0, -1 ), ( 1, -1 ), ( -1, 0 ), ( 1, 0 ), ( -1, 1 ), ( 0, 1 ), ( 1, 1 ) ]
    in
    -- neighboring tiles differ by at most about 0.075 in volcanism, so tiles below
    -- 0.2 can't be next to volcanic ground and skip the (slow) check
    if isGrass && env.volcanism > 0.2 && nearVolcanic () then
        DirtDark

    else
        terrain


withFoliage : Environment -> Environment
withFoliage env =
    { env | foliage = Simplex.fractal2d { steps = 3, stepSize = 8, persistence = 2, scale = 2 } permTable (toFloat env.x) (toFloat env.y) }


{-| The neighborhood of every tile in the chunk, in the order the lookup tables
are laid out (rows top to bottom). Shared by all the terrain layers.
-}
neighborhoods : Matrix ( Terrain, Environment ) -> List (List (Maybe ( Neighbors Terrain, Seed )))
neighborhoods matrix =
    List.range 2 (chunkSize + 1)
        |> List.reverse
        |> List.map
            (\y_ ->
                List.range 2 (chunkSize + 1)
                    |> List.map
                        (\x_ ->
                            getNeighbors x_ y_ matrix
                                |> Maybe.map (\n -> ( mapNeighbors Tuple.first n, (Tuple.second n.center).seed ))
                        )
            )


tilemap : List (List (Maybe ( Neighbors Terrain, Seed ))) -> Terrain -> String
tilemap cells t =
    cells
        |> List.map
            (List.map
                (\cell ->
                    case cell of
                        Just ( neighbors, seed ) ->
                            if t == Beach || anyNeighbor (\t2 -> t2 == t) neighbors then
                                let
                                    bools =
                                        mapNeighbors
                                            (\t2 ->
                                                (t2 == t)
                                                    || (if t == Beach || t == Water then
                                                            t == Beach && t2 /= Water

                                                        else
                                                            Terrain.level t < Terrain.level t2
                                                       )
                                            )
                                            neighbors

                                    tile =
                                        edges bools
                                in
                                if tile == 11 then
                                    seed
                                        |> Random.step (Random.weighted ( 4, 11 ) [ ( 1, 16 ), ( 1, 17 ), ( 1, 18 ) ])
                                        |> Tuple.first

                                else if tile == 1 then
                                    seed
                                        |> Random.step (Random.uniform 1 [ 4 ])
                                        |> Tuple.first

                                else
                                    tile

                            else
                                0

                        Nothing ->
                            0
                )
            )
        |> Png.lookupTable


edges : Neighbors Bool -> Int
edges { topLeft, top, topRight, left, center, right, bottomLeft, bottom, bottomRight } =
    if center then
        if topLeft && top && topRight && left && right && bottomLeft && bottom && bottomRight then
            11

        else if topLeft && top && topRight && left && right && bottomLeft && bottom then
            2

        else if topLeft && top && topRight && left && right && bottom && bottomRight then
            3

        else if topLeft && top && left && right && bottomLeft && bottom && bottomRight then
            5

        else if top && topRight && left && right && bottomLeft && bottom && bottomRight then
            6

        else if left && right && bottomLeft && bottom && bottomRight then
            8

        else if top && topRight && right && bottom && bottomRight then
            10

        else if topLeft && top && left && bottomLeft && bottom then
            12

        else if topLeft && top && topRight && left && right then
            14

        else if top && topRight && left && right && bottomLeft && bottom then
            19

        else if topLeft && top && left && right && bottom && bottomRight then
            20

        else if center && right && bottom && bottomRight then
            7

        else if left && bottomLeft && bottom then
            9

        else if top && topRight && right then
            13

        else if topLeft && top && left then
            15

        else
            1

    else
        0


type alias Neighbors a =
    { topLeft : a
    , top : a
    , topRight : a
    , left : a
    , center : a
    , right : a
    , bottomLeft : a
    , bottom : a
    , bottomRight : a
    }


mapNeighbors : (a -> b) -> Neighbors a -> Neighbors b
mapNeighbors fn neighbors =
    { topLeft = fn neighbors.topLeft
    , top = fn neighbors.top
    , topRight = fn neighbors.topRight
    , left = fn neighbors.left
    , center = fn neighbors.center
    , right = fn neighbors.right
    , bottomLeft = fn neighbors.bottomLeft
    , bottom = fn neighbors.bottom
    , bottomRight = fn neighbors.bottomRight
    }


anyNeighbor : (a -> Bool) -> Neighbors a -> Bool
anyNeighbor predicate neighbors =
    List.any predicate
        [ neighbors.topLeft
        , neighbors.top
        , neighbors.topRight
        , neighbors.left
        , neighbors.center
        , neighbors.right
        , neighbors.bottomLeft
        , neighbors.bottom
        , neighbors.bottomRight
        ]


getNeighbors : Int -> Int -> Matrix a -> Maybe (Neighbors a)
getNeighbors x y matrix =
    Just Neighbors
        |> Maybe.andMap (Matrix.get (x - 1) (y + 1) matrix)
        |> Maybe.andMap (Matrix.get x (y + 1) matrix)
        |> Maybe.andMap (Matrix.get (x + 1) (y + 1) matrix)
        |> Maybe.andMap (Matrix.get (x - 1) y matrix)
        |> Maybe.andMap (Matrix.get x y matrix)
        |> Maybe.andMap (Matrix.get (x + 1) y matrix)
        |> Maybe.andMap (Matrix.get (x - 1) (y - 1) matrix)
        |> Maybe.andMap (Matrix.get x (y - 1) matrix)
        |> Maybe.andMap (Matrix.get (x + 1) (y - 1) matrix)
