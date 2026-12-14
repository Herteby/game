module Evergreen.V23.Chunk exposing (..)

import Evergreen.V23.Object
import Evergreen.V23.Terrain
import Matrix


type alias Chunk =
    { textures : List ( Evergreen.V23.Terrain.Terrain, String )
    , terrain : Matrix.Matrix Evergreen.V23.Terrain.Terrain
    , objects : List (List (Maybe Evergreen.V23.Object.Object))
    , minimap : String
    }


type Request a
    = Pending
    | Done a
