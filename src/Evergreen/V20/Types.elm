module Evergreen.V20.Types exposing (..)

import Evergreen.V20.Account
import AltMath.Vector2
import Browser.Dom
import Browser.Events
import Evergreen.V20.Character
import Evergreen.V20.Chunk
import Dict
import Evergreen.V20.Hash
import Keyboard.Key
import Lamdera
import Evergreen.V20.Playground
import Evergreen.V20.Playground.Internal
import Set
import Time
import WebGL
import WebGL.Texture


type alias LoginModel = 
    { username : String
    , password : String
    , failed : Bool
    }


type alias RegisterModel = 
    { username : String
    , password : String
    , password2 : String
    , characterPicker : Bool
    , character : (Maybe Int)
    , failed : Bool
    , blurred : Bool
    }


type Message
    = SystemMessage String
    | UserMessage 
    { username : String
    , skin : Int
    , message : String
    }


type alias Bubble = 
    { message : String
    , until : Int
    }


type alias Stick = 
    { id : Int
    , origin : AltMath.Vector2.Vec2
    , current : AltMath.Vector2.Vec2
    }


type alias GameModel = 
    { time : Evergreen.V20.Playground.Time
    , screen : Evergreen.V20.Playground.Screen
    , visibility : Browser.Events.Visibility
    , keyboard : (List Keyboard.Key.Key)
    , textures : Evergreen.V20.Playground.Internal.TextureManager
    , totalToLoad : (Set.Set String)
    , entities : (List WebGL.Entity)
    , username : String
    , player : Evergreen.V20.Character.Character
    , others : (Dict.Dict String (Evergreen.V20.Character.Character, AltMath.Vector2.Vec2))
    , bubbles : (Dict.Dict String Bubble)
    , chunks : (Dict.Dict (Int, Int) (Evergreen.V20.Chunk.Request Evergreen.V20.Chunk.Chunk))
    , messages : (List (Int, Message))
    , chatInput : (Maybe String)
    , messageI : Int
    , showPlayerList : Bool
    , lastUpdate : (Int, Evergreen.V20.Character.Character)
    , fps : (List Int)
    , showMinimap : Bool
    , starting : Bool
    , stick : (Maybe Stick)
    }


type Page
    = Connecting
    | StartPage
    | LoginPage LoginModel
    | RegisterPage RegisterModel
    | GamePage GameModel


type alias FrontendModel =
    { page : Page
    , music : (Maybe Int)
    , muted : Bool
    , showCredits : Bool
    }


type alias BackendModel =
    { accounts : (List Evergreen.V20.Account.Account)
    , chunks : (Dict.Dict (Int, Int) Evergreen.V20.Chunk.Chunk)
    , sessions : (Dict.Dict Lamdera.SessionId String)
    }


type LoginMsg
    = LoginUsername String
    | LoginPassword String
    | Submit


type RegisterMsg
    = InputUsername String
    | InputPassword String
    | InputPassword2 String
    | Blurred
    | Next
    | SelectedCharacter Int
    | Register


type GameMsg
    = KeyDown Keyboard.Key.Key
    | KeyUp Keyboard.Key.Key
    | Tick Time.Posix
    | GotViewport Browser.Dom.Viewport
    | Resized Evergreen.V20.Playground.Screen
    | VisibilityChanged Browser.Events.Visibility
    | GotTexture (Result (String, WebGL.Texture.Error) (String, WebGL.Texture.Texture))
    | ChatInput String
    | ToggleMinimap
    | TogglePlayerList
    | RemoveMessage Int
    | TouchStart Int AltMath.Vector2.Vec2
    | TouchMove Int AltMath.Vector2.Vec2
    | TouchEnd Int
    | OpenChat
    | Noop2


type FrontendMsg
    = LoginMsg LoginMsg
    | RegisterMsg RegisterMsg
    | GameMsg GameMsg
    | GotoLogin
    | GotoRegister
    | GotTime Evergreen.V20.Account.Account (Dict.Dict String Evergreen.V20.Character.Character) Time.Posix
    | StartMusic
    | PlayTrack Int
    | TrackEnded
    | ToggleMute
    | LoadedMuted Bool
    | ToggleCredits
    | Noop


type ToBackend
    = CheckName String
    | CreateAccount String Evergreen.V20.Hash.Hash Int
    | Login String Evergreen.V20.Hash.Hash
    | UpdatePlayer Evergreen.V20.Character.Character
    | SendMessage String
    | GetChunk Int Int


type BackendMsg
    = BNoop
    | ClientConnected Lamdera.SessionId Lamdera.ClientId
    | PregenerateChunks (List (Int, Int))


type ToFrontend
    = LoggedIn Evergreen.V20.Account.Account (Dict.Dict String Evergreen.V20.Character.Character)
    | NotLoggedIn
    | OtherLoggedIn String
    | CheckNameResponse Bool
    | WrongUsernameOrPassword
    | UsernameAlreadyExists
    | UpdateOtherPlayer String Evergreen.V20.Character.Character
    | GotMessage Message
    | ChunkResponse Int Int Evergreen.V20.Chunk.Chunk