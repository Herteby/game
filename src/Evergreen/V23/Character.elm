module Evergreen.V23.Character exposing (..)

import AltMath.Vector2


type Direction
    = Up
    | Down
    | Left
    | Right


type Speed
    = Standing
    | Walking
    | Sprinting
    | Strolling


type Emote
    = ShakeHead
    | Nod
    | Laugh
    | Surprised


type alias Character =
    { coords : AltMath.Vector2.Vec2
    , direction : Direction
    , speed : Speed
    , skin : Int
    , emote : Maybe ( Emote, Int )
    }
