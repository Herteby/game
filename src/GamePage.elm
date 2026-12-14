module GamePage exposing (..)

import Account exposing (Account)
import AltMath.Vector2 as Vec2 exposing (Vec2)
import Browser.Dom
import Browser.Events exposing (Visibility(..))
import Animal
import Character exposing (Character, Direction(..), Speed(..))
import Chunk exposing (Chunk, Request(..))
import Dict exposing (Dict)
import Env
import FontAwesome.Icon exposing (Icon)
import FontAwesome.Solid as Solid
import Html exposing (..)
import Html.Attributes as Attributes exposing (..)
import Html.Events exposing (..)
import Html.Keyed
import Html.Lazy exposing (..)
import Json.Decode as Decode
import Keyboard.Key as Key
import Lamdera
import Maybe.Extra as Maybe
import Minimap
import Playground exposing (Computer, Keyboard, Screen, Shape)
import Playground.Internal exposing (TextureManager)
import Set exposing (Set)
import Sound
import Task
import Terrain
import Time
import Types exposing (..)
import UI exposing (..)
import UI.Icon as Icon
import WebGL
import WebGL.Shape2d
import WebGL.Texture as Texture exposing (Texture)
import World


init : Account -> Dict String Character -> Time.Posix -> ( GameModel, Cmd GameMsg )
init account others posix =
    ( { time = { now = Time.posixToMillis posix, delta = 0 }
      , screen = toScreen 600 600
      , visibility = Visible
      , keyboard = []
      , textures = { done = Dict.empty, loading = Set.empty }
      , totalToLoad = Set.empty
      , entities = []
      , username = account.username
      , player = account.character
      , others = Dict.map (\_ c -> ( c, c.coords )) others
      , animals = Dict.empty
      , bubbles = Dict.empty
      , chunks = Dict.empty
      , messages = []
      , chatInput = Nothing
      , messageI = 0
      , showPlayerList = False
      , lastUpdate = ( 0, account.character )
      , fps = []
      , showMinimap = False
      , starting = True
      , stick = Nothing
      }
    , Task.perform GotViewport Browser.Dom.getViewport
    )


subscriptions : GameModel -> Sub GameMsg
subscriptions model =
    case model.visibility of
        Hidden ->
            Browser.Events.onVisibilityChange VisibilityChanged

        Visible ->
            Sub.batch
                [ Browser.Events.onKeyUp (Decode.field "keyCode" Decode.int |> Decode.map (Key.fromCode >> KeyUp))
                , Browser.Events.onKeyDown
                    (Decode.field "repeat" Decode.bool
                        |> Decode.andThen
                            (\repeat ->
                                if repeat then
                                    Decode.fail ""

                                else
                                    Decode.field "keyCode" Decode.int
                                        |> Decode.map (Key.fromCode >> KeyDown)
                            )
                    )
                , Browser.Events.onAnimationFrame Tick
                , Browser.Events.onVisibilityChange VisibilityChanged
                , Browser.Events.onResize (\w h -> Resized <| toScreen (toFloat w) (toFloat h))
                ]


update : GameMsg -> GameModel -> ( GameModel, Cmd GameMsg )
update msg model =
    case msg of
        KeyDown key ->
            if key == Key.Enter then
                case model.chatInput of
                    Just "" ->
                        ( { model | chatInput = Nothing, keyboard = [] }, Cmd.none )

                    Just message ->
                        -- show our own bubble right away; the backend's echo just restarts its timer
                        ( { model | chatInput = Nothing, keyboard = [] }
                            |> addBubble (UserMessage { username = model.username, skin = model.player.skin, message = message })
                        , Lamdera.sendToBackend (SendMessage message)
                        )

                    Nothing ->
                        ( { model | chatInput = Just "", keyboard = [] }
                        , Browser.Dom.focus "chatInput" |> Task.attempt (always Noop2)
                        )

            else
                case ( Character.emoteForKey key, model.chatInput ) of
                    ( Just emote, Nothing ) ->
                        let
                            player =
                                model.player
                        in
                        ( { model | player = { player | emote = Just ( emote, model.time.now ) } }, Cmd.none )

                    _ ->
                        ( { model | keyboard = key :: model.keyboard }, Cmd.none )

        KeyUp key ->
            ( { model | keyboard = List.filter ((/=) key) model.keyboard }, Cmd.none )

        GotViewport { viewport } ->
            ( { model | screen = toScreen viewport.width viewport.height }
            , Cmd.none
            )

        Resized newScreen ->
            ( { model | screen = newScreen }
            , Cmd.none
            )

        VisibilityChanged vis ->
            ( { model
                | time = { now = model.time.now, delta = 0 }
                , keyboard = []
                , stick = Nothing
              }
            , Cmd.none
            )

        GotTexture r ->
            ( { model
                | textures = gotTextures r model.textures
              }
            , Cmd.none
            )

        Tick posix ->
            let
                now =
                    Time.posixToMillis posix

                delta =
                    now - model.time.now

                ( lastUpdate, cmd_ ) =
                    if model.player /= Tuple.second model.lastUpdate && (model.time.now > Tuple.first model.lastUpdate + 250) then
                        ( ( model.time.now, model.player )
                        , Lamdera.sendToBackend (UpdatePlayer model.player)
                        )

                    else
                        ( model.lastUpdate, Cmd.none )

                ( entities, missing ) =
                    WebGL.Shape2d.toEntities model.textures.done model.screen (render model)

                ( textures, cmd__ ) =
                    requestTexture missing model.textures

                player =
                    if model.chatInput == Nothing then
                        Character.update (World.blocked (World.loaded model.chunks)) model.time (movementInput model) model.player

                    else
                        model.player

                -- a foot lands every 250ms of the walk animation (see Character.render)
                step =
                    now // 250

                footstep =
                    if player.speed /= Standing && step /= model.time.now // 250 then
                        World.terrainAt (World.loaded model.chunks) { x = player.coords.x, y = player.coords.y + Character.feetOffset }
                            |> Maybe.map (Sound.footstep step)
                            |> Maybe.withDefault Cmd.none

                    else
                        Cmd.none
            in
            ( { model
                | time = { now = now, delta = delta }
                , entities = entities
                , lastUpdate = lastUpdate
                , textures = textures
                , player = player
                , others = Dict.map (\_ ( c, coords ) -> ( c, Character.interpolate model.time c coords )) model.others
                , animals = Dict.map (\_ ( c, coords ) -> ( c, Character.interpolate model.time c coords )) model.animals
                , fps = 1000 // model.time.delta :: model.fps |> List.take 60
              }
            , Cmd.batch [ cmd_, cmd__, footstep ]
            )
                -- the 4x4 chunks around the player
                |> (\result ->
                        List.foldl
                            (\( x, y ) -> andThen (checkChunk x y))
                            result
                            (World.chunksAround model.player.coords)
                   )
                |> andThen setTotalToLoad

        ChatInput message ->
            ( { model | chatInput = Just message }, Cmd.none )

        OpenChat ->
            ( { model | chatInput = Just "", keyboard = [] }
            , Browser.Dom.focus "chatInput" |> Task.attempt (always Noop2)
            )

        TouchStart id pos ->
            case model.stick of
                Nothing ->
                    ( { model
                        | stick = Just { id = id, origin = pos, current = pos }

                        -- touching the world closes an empty chat box, so the player can walk again
                        , chatInput =
                            if model.chatInput == Just "" then
                                Nothing

                            else
                                model.chatInput
                      }
                    , Cmd.none
                    )

                Just _ ->
                    ( model, Cmd.none )

        TouchMove id pos ->
            case model.stick of
                Just stick ->
                    if stick.id == id then
                        ( { model | stick = Just { stick | current = pos } }, Cmd.none )

                    else
                        ( model, Cmd.none )

                Nothing ->
                    ( model, Cmd.none )

        TouchEnd id ->
            if Maybe.map .id model.stick == Just id then
                ( { model | stick = Nothing }, Cmd.none )

            else
                ( model, Cmd.none )

        ClearChunks ->
            ( model, Lamdera.sendToBackend ClearAllChunks )

        ToggleMinimap ->
            ( { model | showMinimap = not model.showMinimap }, Cmd.none )

        TogglePlayerList ->
            ( { model | showPlayerList = not model.showPlayerList }, Cmd.none )

        RemoveMessage i ->
            ( { model | messages = List.filter (\( i_, m ) -> i_ /= i) model.messages }
            , Cmd.none
            )

        Noop2 ->
            ( model, Cmd.none )


andThen : (model -> ( model, Cmd msg )) -> ( model, Cmd msg ) -> ( model, Cmd msg )
andThen fn ( model, cmd ) =
    fn model |> Tuple.mapSecond (\cmd_ -> Cmd.batch [ cmd, cmd_ ])


checkChunk x y model =
    if Dict.get ( x, y ) model.chunks == Nothing then
        ( { model | chunks = Dict.insert ( x, y ) Pending model.chunks }
        , Lamdera.sendToBackend (GetChunk x y)
        )

    else
        ( model, Cmd.none )


setTotalToLoad model =
    ( if model.starting then
        { model
            | totalToLoad = Set.union model.totalToLoad model.textures.loading
            , starting = calculateRemaining model > 0
        }

      else
        model
    , Cmd.none
    )


calculateRemaining : GameModel -> Int
calculateRemaining model =
    Set.size model.textures.loading
        + (model.chunks
            |> Dict.values
            |> List.filter ((==) Pending)
            |> List.length
          )


{-| `toMsg` wraps the page's messages, and `extraButtons` (from Frontend, like the
mute button) go after the page's own buttons in the bottom left row
-}
view : (GameMsg -> msg) -> List (Html msg) -> GameModel -> Html msg
view toMsg extraButtons model =
    if model.starting then
        let
            remaining =
                calculateRemaining model

            toLoad =
                Set.size model.totalToLoad + List.length (World.chunksAround model.player.coords)
        in
        loadingBar toLoad (toLoad - remaining)

    else
        div []
            [ gameView model |> Html.map toMsg
            , div [ class "bottomLeft" ]
                ((lazy2 chat model.messages model.chatInput
                    :: [ uiButton Solid.users "Open player list" TogglePlayerList
                       , uiButton Solid.map "Show map" ToggleMinimap
                       ]
                    ++ (case Env.mode of
                            -- for trying out changes to the world generator
                            Env.Development ->
                                [ uiButton Solid.redo "Regenerate the world (dev only)" ClearChunks ]

                            Env.Production ->
                                []
                       )
                 )
                    |> List.map (Html.map toMsg)
                    |> (\buttons -> buttons ++ extraButtons)
                )
            ]


gameView : GameModel -> Html GameMsg
gameView model =
    div []
            [ WebGL.toHtmlWith webGLOption
                ([ Attributes.width (round model.screen.width)
                 , Attributes.height (round model.screen.height)
                 , class "gameCanvas"
                 ]
                    ++ starsBackground model
                    ++ touchEvents
                )
                model.entities
            , Minimap.view
                (if model.showMinimap then
                    { width = round model.screen.width, height = round model.screen.height, fullscreen = True }

                 else
                    { width = Minimap.cornerSize, height = Minimap.cornerSize, fullscreen = False }
                )
                model.player.coords
                (model.player.coords :: List.map Tuple.second (Dict.values model.others))
                (List.map Tuple.second (Dict.values model.animals))
                model.chunks
            , joystick model.stick
            , info model
            , namePlates (zoomLevel model.keyboard) model.player model.others
            , speechBubbles model
            , if model.showPlayerList then
                playerList model.others

              else
                none
            ]


webGLOption : List WebGL.Option
webGLOption =
    [ WebGL.alpha True
    , WebGL.depth 1
    , WebGL.clearColor 0 0 0 0
    ]


{-| The canvas is cleared to transparent, so unloaded chunks show this starry
sky (public/stars.png, made by tools/stars.py). It scrolls at half speed, like
something far away.
-}
starsBackground : GameModel -> List (Html.Attribute msg)
starsBackground model =
    let
        zoom =
            zoomLevel model.keyboard

        px n =
            String.fromInt (round n) ++ "px"
    in
    [ style "background" "#000 url(/stars.png) repeat"
    , style "image-rendering" "pixelated"
    , style "background-size" (px (256 * zoom))
    , style "background-position"
        (px (-model.player.coords.x * zoom / 2) ++ " " ++ px (model.player.coords.y * zoom / 2))
    ]


info : GameModel -> Html msg
info { fps, player } =
    div [ class "coords" ]
        [ div [] [ text <| "fps: " ++ (String.fromInt <| List.sum fps // List.length fps) ]
        , div [] [ text ("x: " ++ String.fromInt (round player.coords.x)) ]
        , div [] [ text ("y: " ++ String.fromInt (round player.coords.y)) ]
        ]


chat : List ( Int, Message ) -> Maybe String -> Html GameMsg
chat messages chatInput =
    div [ class "chat" ]
            [ messages
                |> List.reverse
                |> List.map
                    (\( i, m ) ->
                        ( String.fromInt i
                        , case m of
                            UserMessage { username, skin, message } ->
                                div [ class "message" ]
                                    [ div [ class "avatar", style "background-image" ("url(" ++ Character.url skin ++ ")") ] []
                                    , div []
                                        [ div [ class "username" ] [ text username ]
                                        , div [] [ text message ]
                                        ]
                                    ]

                            SystemMessage message ->
                                div [ class "system message" ]
                                    [ text message
                                    ]
                        )
                    )
                |> Html.Keyed.node "div" []
            , case chatInput of
                Just message ->
                    input
                        [ class "chatInput"
                        , value message
                        , onInput ChatInput
                        , id "chatInput"
                        ]
                        []

                Nothing ->
                    div [ class "chatHint", onClick OpenChat ]
                        [ span [ class "keyboardOnly" ] [ text "Press enter to chat" ]
                        , span [ class "touchOnly" ] [ text "Tap here to chat" ]
                        ]
            ]


{-| How far (screen pixels) the finger must drag before the character moves, and before it sprints
-}
stickDeadZone : Float
stickDeadZone =
    10


stickSprintAt : Float
stickSprintAt =
    70


{-| The joystick ring's radius; the knob stays inside it
-}
stickRadius : Float
stickRadius =
    50


{-| Sprinting (Shift, or dragging the joystick far) is a dev feature
-}
canSprint : Bool
canSprint =
    case Env.mode of
        Env.Development ->
            True

        Env.Production ->
            False


movementInput : GameModel -> Character.Input
movementInput model =
    let
        input =
            movementInput_ model
    in
    { input | sprint = input.sprint && canSprint }


movementInput_ : GameModel -> Character.Input
movementInput_ model =
    case model.stick of
        Just { origin, current } ->
            let
                -- screen y grows downwards, world y upwards
                delta =
                    { x = current.x - origin.x, y = origin.y - current.y }

                length =
                    Vec2.length delta
            in
            if length < stickDeadZone then
                { dir = { x = 0, y = 0 }, sprint = False }

            else
                { dir = Vec2.normalize delta, sprint = length > stickSprintAt }

        Nothing ->
            Character.keyboardInput model.keyboard


touchEvents : List (Attribute GameMsg)
touchEvents =
    let
        touch toMsg =
            Decode.map3 (\id x y -> toMsg id { x = x, y = y })
                (Decode.at [ "changedTouches", "0", "identifier" ] Decode.int)
                (Decode.at [ "changedTouches", "0", "clientX" ] Decode.float)
                (Decode.at [ "changedTouches", "0", "clientY" ] Decode.float)

        ended =
            Decode.at [ "changedTouches", "0", "identifier" ] Decode.int |> Decode.map TouchEnd
    in
    [ on "touchstart" (touch TouchStart)
    , on "touchmove" (touch TouchMove)
    , on "touchend" ended
    , on "touchcancel" ended
    ]


joystick : Maybe Stick -> Html msg
joystick maybeStick =
    case maybeStick of
        Just { origin, current } ->
            let
                delta =
                    Vec2.sub current origin

                length =
                    Vec2.length delta

                knob =
                    if length > stickRadius then
                        Vec2.scale (stickRadius / length) delta

                    else
                        delta

                px n =
                    String.fromFloat n ++ "px"
            in
            div
                [ classList [ ( "joystick", True ), ( "sprinting", canSprint && length > stickSprintAt ) ]
                , style "left" (px origin.x)
                , style "top" (px origin.y)
                ]
                [ div [ class "knob", style "transform" ("translate(" ++ px knob.x ++ "," ++ px knob.y ++ ")") ] [] ]

        Nothing ->
            none


uiButton : Icon -> String -> msg -> Html msg
uiButton icon title msg =
    button
        [ class "uiButton"
        , onClick msg
        , Attributes.title title
        ]
        [ Icon.view [] icon ]


{-| World pixels from a character's coords up to the top of its head
(the sprite is 36px tall, centered on the coords)
-}
headHeight : Float
headHeight =
    18


{-| Screen pixels a name plate takes up
-}
namePlateHeight : Float
namePlateHeight =
    18


namePlates : Float -> Character -> Dict String ( Character, Vec2 ) -> Html GameMsg
namePlates zoom player others =
    div [ class "namePlates overlay" ]
        [ Dict.toList others
            |> List.map
                (\( username, ( _, { x, y } ) ) ->
                    div
                        [ class "namePlate"
                        , style "top" (px ((player.coords.y - y - headHeight) * zoom - namePlateHeight))
                        , style "left" (px ((x - player.coords.x) * zoom))
                        ]
                        [ text username ]
                )
            |> div []
        ]


{-| Show a chat message over the head of whoever sent it. Longer messages stay up longer.
-}
addBubble : Message -> GameModel -> GameModel
addBubble message model =
    case message of
        UserMessage m ->
            { model
                | bubbles =
                    Dict.insert m.username
                        { message = m.message
                        , until = model.time.now + clamp 4000 12000 (2500 + 60 * String.length m.message)
                        }
                        model.bubbles
            }

        SystemMessage _ ->
            model


speechBubbles : GameModel -> Html GameMsg
speechBubbles { username, player, others, bubbles, time, keyboard } =
    let
        zoom =
            zoomLevel keyboard
    in
    div [ class "speechBubbles" ]
        [ bubbles
            |> Dict.toList
            |> List.filterMap
                (\( name, bubble ) ->
                    if bubble.until < time.now then
                        Nothing

                    else
                        (if name == username then
                            Just ( player.coords, False )

                         else
                            Dict.get name others |> Maybe.map (\( _, coords ) -> ( coords, True ))
                        )
                            |> Maybe.map
                                (\( { x, y }, hasNamePlate ) ->
                                    div
                                        [ class "speechBubble"
                                        , style "top"
                                            (px
                                                ((player.coords.y - y - headHeight) * zoom
                                                    - (if hasNamePlate then
                                                        namePlateHeight + 4

                                                       else
                                                        4
                                                      )
                                                )
                                            )
                                        , style "left" (px ((x - player.coords.x) * zoom))
                                        ]
                                        [ text bubble.message ]
                                )
                )
            |> div []
        ]


playerList : Dict String ( Character, Vec2 ) -> Html GameMsg
playerList players =
    modal (Just TogglePlayerList)
        [ div [ class "header" ] [ textSpan "Players" ]
        , div [ class "body" ]
            (Dict.toList players
                |> List.map
                    (\( username, ( character, coords ) ) ->
                        div [ class "player" ]
                            [ div [ class "avatar", style "background-image" ("url(" ++ Character.url character.skin ++ ")") ] []
                            , textSpan username
                            , textSpan ("x: " ++ String.fromInt (round character.coords.x))
                            , textSpan ("y: " ++ String.fromInt (round character.coords.y))
                            ]
                    )
            )
        ]


loadingBar : Int -> Int -> Html msg
loadingBar toLoad progress =
    let
        percent =
            String.fromInt (progress * 100 // toLoad) ++ "%"
    in
    div [ class "loading" ]
        [ div [ class "bar", style "width" percent ] []
        , textSpan (String.fromInt progress ++ " / " ++ String.fromInt toLoad)
        ]


{-| Screen pixels per world pixel: 2, or 1 (zoomed out) while holding space
-}
zoomLevel : List Key.Key -> Float
zoomLevel keyboard =
    if List.member Key.Spacebar keyboard then
        1

    else
        2


render : GameModel -> List Shape
render game =
    let
        zoom =
            zoomLevel game.keyboard

        onScreen =
            { left = game.player.coords.x - game.screen.width / 2 / zoom
            , right = game.player.coords.x + game.screen.width / 2 / zoom
            , bottom = game.player.coords.y - game.screen.height / 2 / zoom
            , top = game.player.coords.y + game.screen.height / 2 / zoom
            }

        ( ground, objects ) =
            game.chunks
                |> Dict.foldr
                    (\coords chunk (( groundAcc, objectsAcc ) as acc) ->
                        case chunk of
                            Done chunk_ ->
                                if World.chunkVisible onScreen coords then
                                    let
                                        ( g, o ) =
                                            World.renderChunk game.time.now onScreen coords chunk_
                                    in
                                    ( g ++ groundAcc, o ++ objectsAcc )

                                else
                                    acc

                            Pending ->
                                acc
                    )
                    ( [], [] )

        characters =
            ((game.player |> (\c -> ( c, c.coords ))) :: Dict.values game.others)
                |> List.map
                    (\( c, coords ) ->
                        ( coords.y + Character.feetOffset
                        , Character.render game.time c |> Playground.move coords.x coords.y
                        )
                    )

        animals =
            Dict.values game.animals
                |> List.map
                    (\( c, coords ) ->
                        ( coords.y + Character.feetOffset
                        , Animal.render game.time c |> Playground.move coords.x coords.y
                        )
                    )
    in
    [ ground
        ++ ((objects ++ characters ++ animals)
                -- things further up the screen are further away, so draw them first
                |> List.sortBy (Tuple.first >> negate)
                |> List.map Tuple.second
           )
        |> Playground.group
        |> Playground.scale zoom
        |> Playground.move (negate game.player.coords.x * zoom) (negate game.player.coords.y * zoom)
    ]


toScreen : Float -> Float -> Screen
toScreen width height =
    { width = width
    , height = height
    , top = height / 2
    , left = -width / 2
    , right = width / 2
    , bottom = -height / 2
    }


requestTexture : Set String -> TextureManager -> ( TextureManager, Cmd GameMsg )
requestTexture missing textures =
    missing
        |> Set.foldl
            (\url (( { done, loading }, acc2 ) as acc) ->
                if Set.member url loading then
                    acc

                else
                    ( { loading = Set.insert url loading, done = done }
                    , (Texture.loadWith textureOption url
                        |> Task.map (Tuple.pair url)
                        |> Task.mapError (Tuple.pair url)
                        |> Task.attempt GotTexture
                      )
                        :: acc2
                    )
            )
            ( textures, [] )
        |> Tuple.mapSecond Cmd.batch


textureOption : Texture.Options
textureOption =
    { magnify = Texture.linear
    , minify = Texture.linear
    , horizontalWrap = Texture.clampToEdge
    , verticalWrap = Texture.clampToEdge
    , flipY = True
    }


gotTextures : Result ( String, Texture.Error ) ( String, Texture ) -> TextureManager -> TextureManager
gotTextures r ({ done, loading } as textures) =
    case r of
        Ok ( name, t ) ->
            { done =
                Dict.insert name t done
            , loading = Set.remove name loading
            }

        Err ( name, err ) ->
            textures
