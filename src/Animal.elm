module Animal exposing (..)

{-| The cats and dogs that roam warm chunks. The backend runs them (see `tick`)
and sends them to the players nearby, who draw them like other characters.
-}

import AltMath.Vector2 as Vec2 exposing (Vec2)
import Character exposing (Character, Speed(..))
import Playground
import Random exposing (Generator, Seed)
import Terrain exposing (tileSize)
import World


type alias Animal =
    { char : Character -- its skin is the kind of animal (see `url`)
    , home : ( Int, Int ) -- the chunk it lives in
    , goal : Maybe Vec2 -- where it's wandering to
    , restUntil : Int -- after reaching a goal it stands around until this time
    , behavior : Behavior
    }


type Behavior
    = Wandering { lockedUntil : Int } -- it won't follow anyone before lockedUntil
    | Following { username : String, until : Int }


{-| An animal's home chunk, and which of its animals it is (0 or 1)
-}
type alias Id =
    ( ( Int, Int ), Int )


{-| The positions the frontend gets
-}
type alias Seen =
    List ( Id, Character )


{-| 1-4 are dogs and 5-8 cats, cut from animals1.png
-}
url : Int -> String
url kind =
    "/characters/animals/" ++ String.fromInt kind ++ ".png"


render : Playground.Time -> Character -> Playground.Shape
render time char =
    Character.renderWalk (url char.skin) time char



-- SETTINGS


{-| One in this many chunks has an animal
-}
spawnOdds : Int
spawnOdds =
    5


{-| One in this many chunks with an animal has a second one
-}
pairOdds : Int
pairOdds =
    4


{-| A player this close (2 tiles) gets followed
-}
noticeDistance : Float
noticeDistance =
    2 * tileSize


{-| How long an animal follows a player, and then how long before it follows anyone again
-}
followTime : Int
followTime =
    60 * 1000


{-| How fast animals wander, relative to walking (following is at full speed)
-}
wanderPace : Float
wanderPace =
    0.5


{-| A following animal stops this close to the player
-}
followDistance : Float
followDistance =
    tileSize * 1.5


{-| How often the backend moves the animals (ms), in steps of `stepTime`
-}
tickTime : Float
tickTime =
    200


stepTime : Int
stepTime =
    50



-- SPAWNING


{-| The animals a newly generated chunk gets: one in `spawnOdds` chunks get one,
at a random spot, unless that spot is impassable, volcanic or snow. Then one in
`pairOdds` of those get a second one, by the same rules. It's the same every
time for the same chunk.
-}
spawn : World.GetChunk -> ( Int, Int ) -> List ( Id, Animal )
spawn getChunk ( cx, cy ) =
    let
        seed =
            Random.initialSeed (cx * 7919 + cy * 104729 + 4242)

        animal =
            Random.map2 (\kind coords -> place getChunk ( cx, cy ) kind coords) (Random.int 1 8) (pointIn ( cx, cy ))

        ( ( roll, pairRoll ), seed_ ) =
            Random.step (Random.pair (Random.int 1 spawnOdds) (Random.int 1 pairOdds)) seed

        ( ( first, second ), _ ) =
            Random.step (Random.pair animal animal) seed_
    in
    if roll /= 1 then
        []

    else
        case first of
            Nothing ->
                []

            Just a ->
                ( ( ( cx, cy ), 0 ), a )
                    :: (if pairRoll == 1 then
                            second |> Maybe.map (\b -> [ ( ( ( cx, cy ), 1 ), b ) ]) |> Maybe.withDefault []

                        else
                            []
                       )


{-| An animal at this spot, unless the spot is impassable, volcanic or snow
-}
place : World.GetChunk -> ( Int, Int ) -> Int -> Vec2 -> Maybe Animal
place getChunk home kind coords =
    let
        goodSpot =
            Character.canStand (World.blocked getChunk) coords
                && (case World.terrainAt getChunk { x = coords.x, y = coords.y + Character.feetOffset } of
                        Just Terrain.Volcanic ->
                            False

                        Just Terrain.Snow ->
                            False

                        _ ->
                            True
                   )
    in
    if goodSpot then
        Just
            { char =
                { coords = coords
                , direction = Character.Down
                , speed = Standing
                , skin = kind
                , emote = Nothing
                }
            , home = home
            , goal = Nothing
            , restUntil = 0
            , behavior = Wandering { lockedUntil = 0 }
            }

    else
        Nothing


{-| A random tile center in a chunk, as character coordinates (feet on the tile)
-}
pointIn : ( Int, Int ) -> Generator Vec2
pointIn ( cx, cy ) =
    let
        size =
            toFloat World.chunkSize * tileSize

        coord c =
            Random.int 0 (World.chunkSize - 1)
                |> Random.map (\i -> toFloat c * size - size / 2 + (toFloat i + 0.5) * tileSize)
    in
    Random.map2 (\x y -> { x = x, y = y - Character.feetOffset }) (coord cx) (coord cy)



-- BEHAVIOR


type alias Player =
    { username : String, coords : Vec2 }


{-| Move an animal along by `tickTime`
-}
tick : World.GetChunk -> Int -> List Player -> Animal -> Seed -> ( Animal, Seed )
tick getChunk now players animal seed =
    let
        behavior =
            case animal.behavior of
                Following { username, until } ->
                    if now >= until then
                        Wandering { lockedUntil = now + followTime }

                    else if not (List.any (\p -> p.username == username) players) then
                        -- they logged out
                        Wandering { lockedUntil = now }

                    else
                        animal.behavior

                Wandering { lockedUntil } ->
                    case
                        players
                            |> List.filter (\p -> Vec2.distance p.coords animal.char.coords < noticeDistance)
                            |> List.sortBy (\p -> Vec2.distance p.coords animal.char.coords)
                            |> List.head
                    of
                        Just p ->
                            if now >= lockedUntil then
                                Following { username = p.username, until = now + followTime }

                            else
                                animal.behavior

                        Nothing ->
                            animal.behavior

        animal_ =
            if behavior /= animal.behavior then
                -- start over: wandering picks a new spot at home, so it walks back
                { animal | behavior = behavior, goal = Nothing, restUntil = now }

            else
                animal
    in
    case behavior of
        Following { username } ->
            case List.filter (\p -> p.username == username) players of
                p :: _ ->
                    let
                        distance =
                            Vec2.distance p.coords animal_.char.coords
                    in
                    ( { animal_
                        | char =
                            if distance > followDistance then
                                walk getChunk now 1 p.coords (distance - followDistance) animal_.char

                            else
                                stand animal_.char
                      }
                    , seed
                    )

                [] ->
                    ( animal_, seed )

        Wandering _ ->
            case animal_.goal of
                Just goal ->
                    let
                        char =
                            walk getChunk now wanderPace goal (Vec2.distance goal animal_.char.coords) animal_.char
                    in
                    if Vec2.distance char.coords goal < 0.5 || char.coords == animal_.char.coords then
                        -- arrived, or stuck against something: rest a while
                        let
                            ( rest, seed_ ) =
                                Random.step (Random.int 1000 10000) seed
                        in
                        ( { animal_ | char = stand char, goal = Nothing, restUntil = now + rest }, seed_ )

                    else
                        ( { animal_ | char = char }, seed )

                Nothing ->
                    if now >= animal_.restUntil then
                        let
                            ( goal, seed_ ) =
                                Random.step (pointIn animal_.home) seed
                        in
                        if Character.canStand (World.blocked getChunk) goal then
                            ( { animal_ | goal = Just goal }, seed_ )

                        else
                            -- try another spot next tick
                            ( animal_, seed_ )

                    else
                        ( { animal_ | char = stand animal_.char }, seed )


{-| Walk towards a point for `tickTime`, but no further than `maxDistance`, at
`pace` times the normal walking speed. Slower than normal shows as Strolling.
Animals never sprint, since sprinting is only a dev feature.
-}
walk : World.GetChunk -> Int -> Float -> Vec2 -> Float -> Character -> Character
walk getChunk now pace target maxDistance char =
    let
        steps =
            round tickTime // stepTime

        stepLength =
            Character.speed * toFloat stepTime * pace

        go i c =
            let
                remaining =
                    maxDistance - Vec2.distance char.coords c.coords

                distance =
                    Vec2.distance target c.coords
            in
            if remaining <= 0 || distance < 0.01 then
                c

            else
                Character.update (World.blocked getChunk)
                    { now = now - (steps - i) * stepTime, delta = stepTime }
                    { dir = Vec2.scale (pace * min 1 (min remaining distance / stepLength)) (Vec2.direction target c.coords)
                    , sprint = False
                    }
                    c
    in
    List.foldl go char (List.range 1 steps)
        |> (\c ->
                if pace < 1 && c.speed == Walking then
                    { c | speed = Strolling }

                else
                    c
           )


stand : Character -> Character
stand char =
    { char | speed = Standing }
