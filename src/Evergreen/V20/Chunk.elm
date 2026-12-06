module Evergreen.V20.Chunk exposing (..)

import Matrix
import Evergreen.V20.Object
import Evergreen.V20.Terrain


type alias Chunk = 
    { textures : (List (Evergreen.V20.Terrain.Terrain, String))
    , terrain : (Matrix.Matrix Evergreen.V20.Terrain.Terrain)
    , objects : (List (List (Maybe Evergreen.V20.Object.Object)))
    , minimap : String
    }


type Request a
    = Pending
    | Done a