module Evergreen.V23.Account exposing (..)

import Evergreen.V23.Character
import Evergreen.V23.Hash
import Lamdera


type alias Account =
    { username : String
    , passwordHash : Evergreen.V23.Hash.Hash
    , character : Evergreen.V23.Character.Character
    , loggedIn : Maybe Lamdera.ClientId
    }
