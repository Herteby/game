module Evergreen.V20.Account exposing (..)

import Evergreen.V20.Character
import Evergreen.V20.Hash
import Lamdera


type alias Account = 
    { username : String
    , passwordHash : Evergreen.V20.Hash.Hash
    , character : Evergreen.V20.Character.Character
    , loggedIn : (Maybe Lamdera.ClientId)
    }