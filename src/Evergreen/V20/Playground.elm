module Evergreen.V20.Playground exposing (..)

import Evergreen.V20.Playground.Internal


type alias Time = Evergreen.V20.Playground.Internal.Time


type alias Screen = 
    { width : Float
    , height : Float
    , top : Float
    , left : Float
    , right : Float
    , bottom : Float
    }