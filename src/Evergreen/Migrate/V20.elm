module Evergreen.Migrate.V20 exposing (..)

import Dict
import Evergreen.V19.Types as Old
import Evergreen.V20.Types as New
import Lamdera.Migrations exposing (..)


{-| Open pages go back to the start page, where the player can log in again
-}
frontendModel : Old.FrontendModel -> ModelMigration New.FrontendModel New.FrontendMsg
frontendModel old =
    ModelMigrated
        ( { page = New.StartPage
          , music = Nothing
          , muted = False
          , showCredits = False
          }
        , Cmd.none
        )


{-| Starts over with no accounts. The world generation changed, so the chunks
are generated again as people walk around.
-}
backendModel : Old.BackendModel -> ModelMigration New.BackendModel New.BackendMsg
backendModel old =
    ModelMigrated
        ( { accounts = []
          , chunks = Dict.empty
          , sessions = Dict.empty
          }
        , Cmd.none
        )


frontendMsg : Old.FrontendMsg -> MsgMigration New.FrontendMsg New.FrontendMsg
frontendMsg old =
    MsgOldValueIgnored


toBackend : Old.ToBackend -> MsgMigration New.ToBackend New.BackendMsg
toBackend old =
    MsgUnchanged


backendMsg : Old.BackendMsg -> MsgMigration New.BackendMsg New.BackendMsg
backendMsg old =
    MsgOldValueIgnored


toFrontend : Old.ToFrontend -> MsgMigration New.ToFrontend New.FrontendMsg
toFrontend old =
    MsgOldValueIgnored
