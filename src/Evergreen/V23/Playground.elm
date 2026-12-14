module Evergreen.V23.Playground exposing (..)

import Evergreen.V23.Playground.Internal


type alias Time =
    Evergreen.V23.Playground.Internal.Time


type alias Screen =
    { width : Float
    , height : Float
    , top : Float
    , left : Float
    , right : Float
    , bottom : Float
    }
