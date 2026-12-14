module Evergreen.V23.Types exposing (..)

import AltMath.Vector2
import Browser.Dom
import Browser.Events
import Dict
import Evergreen.V23.Account
import Evergreen.V23.Animal
import Evergreen.V23.Character
import Evergreen.V23.Chunk
import Evergreen.V23.Hash
import Evergreen.V23.Playground
import Evergreen.V23.Playground.Internal
import Keyboard.Key
import Lamdera
import Random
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
    , character : Maybe Int
    , failed : Bool
    , blurred : Bool
    }


type alias Bubble =
    { message : String
    , until : Int
    }


type Message
    = SystemMessage String
    | UserMessage
        { username : String
        , skin : Int
        , message : String
        }


type alias Stick =
    { id : Int
    , origin : AltMath.Vector2.Vec2
    , current : AltMath.Vector2.Vec2
    }


type alias GameModel =
    { time : Evergreen.V23.Playground.Time
    , screen : Evergreen.V23.Playground.Screen
    , visibility : Browser.Events.Visibility
    , keyboard : List Keyboard.Key.Key
    , textures : Evergreen.V23.Playground.Internal.TextureManager
    , totalToLoad : Set.Set String
    , entities : List WebGL.Entity
    , username : String
    , player : Evergreen.V23.Character.Character
    , others : Dict.Dict String ( Evergreen.V23.Character.Character, AltMath.Vector2.Vec2 )
    , animals : Dict.Dict Evergreen.V23.Animal.Id ( Evergreen.V23.Character.Character, AltMath.Vector2.Vec2 )
    , bubbles : Dict.Dict String Bubble
    , chunks : Dict.Dict ( Int, Int ) (Evergreen.V23.Chunk.Request Evergreen.V23.Chunk.Chunk)
    , messages : List ( Int, Message )
    , chatInput : Maybe String
    , messageI : Int
    , showPlayerList : Bool
    , lastUpdate : ( Int, Evergreen.V23.Character.Character )
    , fps : List Int
    , showMinimap : Bool
    , starting : Bool
    , stick : Maybe Stick
    }


type Page
    = Connecting
    | StartPage
    | LoginPage LoginModel
    | RegisterPage RegisterModel
    | GamePage GameModel


type alias FrontendModel =
    { page : Page
    , music : Maybe Int
    , muted : Bool
    , showCredits : Bool
    }


type alias BackendModel =
    { accounts : List Evergreen.V23.Account.Account
    , chunks : Dict.Dict ( Int, Int ) Evergreen.V23.Chunk.Chunk
    , sessions : Dict.Dict Lamdera.SessionId String
    , animals : Dict.Dict Evergreen.V23.Animal.Id Evergreen.V23.Animal.Animal
    , seed : Random.Seed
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
    | Resized Evergreen.V23.Playground.Screen
    | VisibilityChanged Browser.Events.Visibility
    | GotTexture (Result ( String, WebGL.Texture.Error ) ( String, WebGL.Texture.Texture ))
    | ChatInput String
    | ToggleMinimap
    | ClearChunks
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
    | GotTime Evergreen.V23.Account.Account (Dict.Dict String Evergreen.V23.Character.Character) Time.Posix
    | StartMusic
    | PlayTrack Int
    | TrackEnded
    | ToggleMute
    | LoadedMuted Bool
    | ToggleCredits
    | Noop


type ToBackend
    = CheckName String
    | CreateAccount String Evergreen.V23.Hash.Hash Int
    | Login String Evergreen.V23.Hash.Hash
    | UpdatePlayer Evergreen.V23.Character.Character
    | SendMessage String
    | GetChunk Int Int
    | ClearAllChunks


type BackendMsg
    = BNoop
    | ClientConnected Lamdera.SessionId Lamdera.ClientId
    | PregenerateChunks (List ( Int, Int ))
    | AnimalTick Time.Posix
    | SpawnAllAnimals


type ToFrontend
    = LoggedIn Evergreen.V23.Account.Account (Dict.Dict String Evergreen.V23.Character.Character)
    | NotLoggedIn
    | OtherLoggedIn String
    | CheckNameResponse Bool
    | WrongUsernameOrPassword
    | UsernameAlreadyExists
    | UpdateOtherPlayer String Evergreen.V23.Character.Character
    | GotMessage Message
    | ChunkResponse Int Int Evergreen.V23.Chunk.Chunk
    | ChunksCleared
    | UpdateAnimals Evergreen.V23.Animal.Seen
