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
    }


type Direction
    = Up
    | Down
    | Left
    | Right


type Speed
    = Standing
    | Walking
    | Sprinting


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
            }

    else
        Nothing


skinList : List Int
skinList =
    List.range 1 45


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

        canStand coords =
            not (List.any (\( ox, oy ) -> blocked { x = coords.x + ox, y = coords.y + oy }) feet)

        tryMove coords delta =
            let
                next =
                    Vec2.add coords delta
            in
            -- If we're already stuck (e.g. spawned inside water) let the player walk out
            if canStand next || not (canStand coords) then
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
                if char.speed == Sprinting then
                    3

                else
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


{-| Where the character's feet are relative to its center, used for depth sorting
-}
feetOffset : Float
feetOffset =
    -16


url : Int -> String
url skin =
    "/characters/" ++ String.fromInt skin ++ ".png"


tile : Int -> Int -> Playground.Shape
tile skin frame =
    Playground.tile 26 36 (url skin) frame


render : Playground.Time -> Character -> Playground.Shape
render time char =
    let
        mod =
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
    tile char.skin frame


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
