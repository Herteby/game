module Evergreen.V23.Animal exposing (..)

import AltMath.Vector2
import Evergreen.V23.Character


type alias Id =
    ( ( Int, Int ), Int )


type Behavior
    = Wandering
        { lockedUntil : Int
        }
    | Following
        { username : String
        , until : Int
        }


type alias Animal =
    { char : Evergreen.V23.Character.Character
    , home : ( Int, Int )
    , goal : Maybe AltMath.Vector2.Vec2
    , restUntil : Int
    , behavior : Behavior
    }


type alias Seen =
    List ( Id, Evergreen.V23.Character.Character )
