module Character exposing (..)

import AltMath.Vector2 as Vec2 exposing (Vec2)
import Keyboard.Key as Key exposing (Key)
import Playground exposing (Computer, Keyboard, Time)
import Playground.Extra as Playground
import Set


type alias Character =
    { coords : Vec2
    , direction : Direction
    , speed : Speed
    , skin : Int
    , emote : Maybe ( Emote, Int )
    }


{-| The emotes, played with keys 1-4. The Int is when it started (time.now).
-}
type Emote
    = ShakeHead
    | Nod
    | Laugh
    | Surprised


type Direction
    = Up
    | Down
    | Left
    | Right


type Speed
    = Standing
    | Walking
    | Sprinting
    | Strolling -- half speed, for wandering animals


{-| Where new characters start out
-}
startCoords : Vec2
startCoords =
    { x = -593, y = -381 }


create : Int -> Maybe Character
create skin =
    if List.member skin skinList then
        Just
            { coords = startCoords
            , direction = Down
            , speed = Standing
            , skin = skin
            , emote = Nothing
            }

    else
        Nothing


{-| The sprite sheets in public/characters, all from Time Fantasy:

  - 1-40: the main heroes (chara1-5)
  - 41-45: the beast tribe heroes
  - 46-69: more heroes (chara6-8, from the monsters pack)

Each one has an emote sheet in public/characters/emotes.

-}
skinList : List Int
skinList =
    List.range 1 69


{-| Movement input: a direction (length 0 to 1) and whether to sprint.
Comes from the keyboard or the touch joystick.
-}
type alias Input =
    { dir : Vec2
    , sprint : Bool
    }


keyboardInput : List Key -> Input
keyboardInput keyboard =
    { dir = toXY keyboard
    , sprint =
        List.any
            (\k ->
                case k of
                    Key.Shift _ ->
                        True

                    _ ->
                        False
            )
            keyboard
    }


update : (Vec2 -> Bool) -> Time -> Input -> Character -> Character
update blocked time { dir, sprint } player =
    let
        d =
            time.delta |> toFloat |> clamp 0 60

        speed_ =
            if sprint then
                speed * 3

            else
                speed

        step =
            Vec2.scale (speed_ * d) dir

        canStand_ =
            canStand blocked

        tryMove coords delta =
            let
                next =
                    Vec2.add coords delta
            in
            -- If we're already stuck (e.g. spawned inside water) let the player walk out
            if canStand_ next || not (canStand_ coords) then
                next

            else
                coords
    in
    { player
        | coords =
            -- Move one axis at a time so the player slides along obstacles
            tryMove (tryMove player.coords { x = step.x, y = 0 }) { x = 0, y = step.y }
        , direction =
            -- the stronger axis wins, so a joystick held mostly sideways faces sideways
            if dir == { x = 0, y = 0 } then
                player.direction

            else if abs dir.y >= abs dir.x then
                if dir.y > 0 then
                    Up

                else
                    Down

            else if dir.x < 0 then
                Left

            else
                Right
        , emote =
            -- walking off ends an emote, and so does finishing it
            case player.emote of
                Just ( _, start ) ->
                    if dir /= { x = 0, y = 0 } || time.now - start >= emoteDuration then
                        Nothing

                    else
                        player.emote

                Nothing ->
                    Nothing
        , speed =
            if dir == { x = 0, y = 0 } then
                Standing

            else if sprint then
                Sprinting

            else
                Walking
    }


interpolate : Time -> Character -> Vec2 -> Vec2
interpolate time char coords =
    if coords == char.coords then
        coords

    else
        let
            sprint =
                case char.speed of
                    Sprinting ->
                        3

                    Strolling ->
                        0.5

                    _ ->
                        1

            d =
                time.delta |> toFloat |> clamp 0 60

            dir =
                Vec2.direction char.coords coords

            newCoords =
                Vec2.add (Vec2.scale (d * speed * sprint) dir) coords
        in
        if Vec2.distance newCoords char.coords < Vec2.distance coords char.coords then
            newCoords

        else
            char.coords


{-| Collision box at the character's feet, relative to its center (sprite is 26x36)
-}
feet : List ( Float, Float )
feet =
    [ ( -6, -17 ), ( 6, -17 ), ( -6, -11 ), ( 6, -11 ) ]


{-| Whether a character can stand here, judging by its feet
-}
canStand : (Vec2 -> Bool) -> Vec2 -> Bool
canStand blocked coords =
    not (List.any (\( ox, oy ) -> blocked { x = coords.x + ox, y = coords.y + oy }) feet)


{-| Where the character's feet are relative to its center, used for depth sorting
-}
feetOffset : Float
feetOffset =
    -16


url : Int -> String
url skin =
    "/characters/" ++ String.fromInt skin ++ ".png"


emoteUrl : Int -> String
emoteUrl skin =
    "/characters/emotes/" ++ String.fromInt skin ++ ".png"


emoteDuration : Int
emoteDuration =
    1200


{-| The emote for keys 1-4
-}
emoteForKey : Key -> Maybe Emote
emoteForKey key =
    case key of
        Key.One ->
            Just ShakeHead

        Key.Two ->
            Just Nod

        Key.Three ->
            Just Laugh

        Key.Four ->
            Just Surprised

        _ ->
            Nothing


render : Playground.Time -> Character -> Playground.Shape
render time char =
    case char.emote of
        Just ( emote, start ) ->
            if time.now - start < emoteDuration then
                renderEmote (time.now - start) char.skin emote

            else
                renderWalk (url char.skin) time char

        Nothing ->
            renderWalk (url char.skin) time char


{-| Each row of an emote sheet is one emote, 3 frames facing down, played 0 1 2 1
-}
renderEmote : Int -> Int -> Emote -> Playground.Shape
renderEmote elapsed skin emote =
    let
        row =
            case emote of
                ShakeHead ->
                    0

                Nod ->
                    3

                Laugh ->
                    6

                Surprised ->
                    9

        frame =
            case modBy 4 (elapsed // 150) of
                3 ->
                    1

                n ->
                    n
    in
    Playground.tile 26 36 (emoteUrl skin) (row + frame)


{-| Standing or walking, from a sheet laid out like the ones in public/characters
-}
renderWalk : String -> Playground.Time -> Character -> Playground.Shape
renderWalk sheet time char =
    let
        -- the walk cycle takes 500ms, slowed down along with strolling
        mod =
            if char.speed == Strolling then
                time.now // 2 |> modBy 500

            else
                time.now |> modBy 500

        row =
            case char.direction of
                Down ->
                    0

                Left ->
                    3

                Right ->
                    6

                Up ->
                    9

        frame =
            if char.speed == Standing then
                row + 1

            else if mod < 125 then
                row

            else if mod < 250 then
                row + 1

            else if mod < 375 then
                row + 2

            else
                row + 1
    in
    Playground.tile 26 36 sheet frame


speed =
    0.2


toXY : List Key -> Vec2
toXY keyboard =
    let
        isDown key =
            List.member key keyboard

        x =
            (if isDown Key.Right || isDown Key.D then
                1

             else
                0
            )
                - (if isDown Key.Left || isDown Key.A then
                    1

                   else
                    0
                  )

        y =
            (if isDown Key.Up || isDown Key.W then
                1

             else
                0
            )
                - (if isDown Key.Down || isDown Key.S then
                    1

                   else
                    0
                  )
    in
    if x /= 0 && y /= 0 then
        { x = x / squareRootOfTwo, y = y / squareRootOfTwo }

    else
        { x = x, y = y }


squareRootOfTwo : Float
squareRootOfTwo =
    sqrt 2
