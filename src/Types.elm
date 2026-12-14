module Types exposing (..)

import Account exposing (Account)
import Animal exposing (Animal)
import AltMath.Vector2 exposing (Vec2)
import Browser.Dom
import Browser.Events exposing (Visibility)
import Character exposing (Character)
import Chunk exposing (Chunk, Request)
import Dict exposing (Dict)
import Hash exposing (Hash)
import Keyboard.Key exposing (Key)
import Lamdera exposing (ClientId, SessionId)
import Random
import Playground exposing (Keyboard, Screen, Time)
import Playground.Internal exposing (TextureManager)
import Set exposing (Set)
import Time
import WebGL exposing (Entity)
import WebGL.Texture as Texture exposing (Texture)


type alias FrontendModel =
    { page : Page
    , music : Maybe Int -- the index of the playing track, Nothing until the first click or keypress
    , muted : Bool
    , showCredits : Bool
    }


type Page
    = Connecting
    | StartPage
    | LoginPage LoginModel
    | RegisterPage RegisterModel
    | GamePage GameModel


type alias BackendModel =
    { accounts : List Account
    , chunks : Dict ( Int, Int ) Chunk
    , sessions : Dict SessionId String
    , animals : Dict Animal.Id Animal
    , seed : Random.Seed
    }


type FrontendMsg
    = LoginMsg LoginMsg
    | RegisterMsg RegisterMsg
    | GameMsg GameMsg
    | GotoLogin
    | GotoRegister
    | GotTime Account (Dict String Character) Time.Posix
    | StartMusic
    | PlayTrack Int
    | TrackEnded
    | ToggleMute
    | LoadedMuted Bool
    | ToggleCredits
    | Noop


type ToBackend
    = CheckName String
    | CreateAccount String Hash Int
    | Login String Hash
    | UpdatePlayer Character
    | SendMessage String
    | GetChunk Int Int
    | ClearAllChunks


type BackendMsg
    = BNoop
    | ClientConnected SessionId ClientId
    | PregenerateChunks (List ( Int, Int ))
    | AnimalTick Time.Posix
    | SpawnAllAnimals -- give every saved chunk its animals, replacing any (the V23 migration sends it)


type ToFrontend
    = LoggedIn Account (Dict String Character)
    | NotLoggedIn
    | OtherLoggedIn String
    | CheckNameResponse Bool
    | WrongUsernameOrPassword
    | UsernameAlreadyExists
    | UpdateOtherPlayer String Character
    | GotMessage Message
    | ChunkResponse Int Int Chunk
    | ChunksCleared
    | UpdateAnimals Animal.Seen


type alias GameModel =
    { time : Time
    , screen : Screen
    , visibility : Visibility
    , keyboard : List Key
    , textures : TextureManager
    , totalToLoad : Set String
    , entities : List Entity
    , username : String
    , player : Character
    , others : Dict String ( Character, Vec2 )
    , animals : Dict Animal.Id ( Character, Vec2 ) -- like others
    , bubbles : Dict String Bubble
    , chunks : Dict ( Int, Int ) (Request Chunk)
    , messages : List ( Int, Message )
    , chatInput : Maybe String
    , messageI : Int
    , showPlayerList : Bool
    , lastUpdate : ( Int, Character )
    , fps : List Int
    , showMinimap : Bool
    , starting : Bool
    , stick : Maybe Stick
    }


{-| The on-screen joystick while a finger is held on the game (screen pixels)
-}
type alias Stick =
    { id : Int
    , origin : Vec2
    , current : Vec2
    }


type GameMsg
    = KeyDown Key
    | KeyUp Key
    | Tick Time.Posix
    | GotViewport Browser.Dom.Viewport
    | Resized Screen
    | VisibilityChanged Browser.Events.Visibility
    | GotTexture (Result ( String, Texture.Error ) ( String, Texture ))
    | ChatInput String
    | ToggleMinimap
    | ClearChunks
    | TogglePlayerList
    | RemoveMessage Int
    | TouchStart Int Vec2
    | TouchMove Int Vec2
    | TouchEnd Int
    | OpenChat
    | Noop2


{-| A speech bubble over a player's head, shown until `until` (Time.now millis)
-}
type alias Bubble =
    { message : String
    , until : Int
    }


type Message
    = SystemMessage String
    | UserMessage { username : String, skin : Int, message : String }


type alias LoginModel =
    { username : String
    , password : String
    , failed : Bool
    }


type LoginMsg
    = LoginUsername String
    | LoginPassword String
    | Submit


type alias RegisterModel =
    { username : String
    , password : String
    , password2 : String
    , characterPicker : Bool
    , character : Maybe Int
    , failed : Bool
    , blurred : Bool
    }


type RegisterMsg
    = InputUsername String
    | InputPassword String
    | InputPassword2 String
    | Blurred
    | Next
    | SelectedCharacter Int
    | Register
