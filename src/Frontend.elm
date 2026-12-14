module Frontend exposing (app, init)

import AltMath.Vector2 exposing (Vec2)
import Browser.Events
import Chunk exposing (Request(..))
import Credits
import Dict exposing (Dict)
import FontAwesome.Solid as Solid
import FontAwesome.Styles
import GamePage
import Html exposing (..)
import Html.Attributes exposing (..)
import Html.Events exposing (onClick)
import Json.Decode as Decode
import Lamdera
import LoginPage
import Music
import Maybe.Extra as Maybe
import Process
import Random
import Sound
import RegisterPage
import Task
import Time
import Types exposing (..)
import UI exposing (..)
import UI.Icon as Icon
import UI.Button as Button exposing (Action(..))
import World


{-| Lamdera applications define 'app' instead of 'main'.

Lamdera.frontend is the same as Browser.application with the
additional update function; updateFromBackend.

-}
app =
    Lamdera.frontend
        { init = \_ _ -> init
        , update = update
        , updateFromBackend = updateFromBackend
        , view =
            \model ->
                { title = "Game"
                , body =
                    [ FontAwesome.Styles.css
                    , node "link"
                        [ rel "stylesheet"
                        , type_ "text/css"
                        , href "style.css"
                        ]
                        []
                    , view model
                    ]
                }
        , subscriptions = subscriptions
        , onUrlChange = \_ -> Noop
        , onUrlRequest = \_ -> Noop
        }


init : ( FrontendModel, Cmd FrontendMsg )
init =
    -- the backend answers the connection with LoggedIn (known session) or NotLoggedIn
    ( { page = Connecting
      , music = Nothing
      , muted = False
      , showCredits = False
      }
    , Cmd.none
    )


subscriptions : FrontendModel -> Sub FrontendMsg
subscriptions model =
    Sub.batch
        [ Sound.loadedMuted LoadedMuted
        , case model.page of
            GamePage gameModel ->
                Sub.map GameMsg (GamePage.subscriptions gameModel)

            _ ->
                Sub.none
        , if model.music == Nothing then
            -- browsers only allow sound after the user has interacted with the page
            Sub.batch
                [ Browser.Events.onMouseDown (Decode.succeed StartMusic)
                , Browser.Events.onKeyDown (Decode.succeed StartMusic)
                ]

          else
            Sub.none
        ]


{-| This is the normal frontend update function. It handles all messages that can occur on the frontend.
-}
update : FrontendMsg -> FrontendModel -> ( FrontendModel, Cmd FrontendMsg )
update msg model =
    case ( msg, model.page ) of
        ( LoginMsg submsg, LoginPage submodel ) ->
            LoginPage.update submsg submodel
                |> with LoginMsg LoginPage model

        ( RegisterMsg submsg, RegisterPage submodel ) ->
            RegisterPage.update submsg submodel
                |> with RegisterMsg RegisterPage model

        ( GotTime account others time, _ ) ->
            GamePage.init account others time
                |> with GameMsg GamePage model

        ( GameMsg submsg, GamePage submodel ) ->
            GamePage.update submsg submodel |> with GameMsg GamePage model

        ( StartMusic, _ ) ->
            ( model
            , if model.music == Nothing then
                Random.generate PlayTrack (Music.next Nothing)

              else
                Cmd.none
            )

        ( PlayTrack i, _ ) ->
            ( { model | music = Just i }, Cmd.none )

        ( TrackEnded, _ ) ->
            ( model, Random.generate PlayTrack (Music.next model.music) )

        ( ToggleMute, _ ) ->
            ( { model | muted = not model.muted }, Sound.setMuted (not model.muted) )

        ( LoadedMuted muted, _ ) ->
            ( { model | muted = muted }, Cmd.none )

        ( ToggleCredits, _ ) ->
            ( { model | showCredits = not model.showCredits }, Cmd.none )

        ( GotoLogin, _ ) ->
            ( { model | page = LoginPage LoginPage.init }, Cmd.none )

        ( GotoRegister, _ ) ->
            ( { model | page = RegisterPage RegisterPage.init }, Cmd.none )

        _ ->
            ( model, Cmd.none )


with msg page model =
    Tuple.mapBoth (\m -> { model | page = page m })
        (Cmd.map msg)


updateFromBackend : ToFrontend -> FrontendModel -> ( FrontendModel, Cmd FrontendMsg )
updateFromBackend msg model =
    let
        ( newModel, cmd ) =
            updateFromBackend_ msg model
    in
    case model.page of
        Connecting ->
            -- the first answer from the backend: the JS side is set up by now, so
            -- ask it for the saved mute setting
            ( newModel, Cmd.batch [ cmd, Sound.getMuted () ] )

        _ ->
            ( newModel, cmd )


updateFromBackend_ : ToFrontend -> FrontendModel -> ( FrontendModel, Cmd FrontendMsg )
updateFromBackend_ msg model =
    case ( msg, model.page ) of
        ( LoggedIn _ _, GamePage _ ) ->
            -- reconnected after a network drop: the game is already running
            ( model, Cmd.none )

        ( LoggedIn account others, _ ) ->
            ( model, Task.perform (GotTime account others) Time.now )

        ( NotLoggedIn, Connecting ) ->
            ( { model | page = StartPage }, Cmd.none )

        ( WrongUsernameOrPassword, LoginPage loginModel ) ->
            ( { model | page = LoginPage { loginModel | failed = True } }, Cmd.none )

        ( CheckNameResponse exists, RegisterPage registerModel ) ->
            if exists then
                ( { model | page = RegisterPage { registerModel | failed = True } }, Cmd.none )

            else
                ( { model | page = RegisterPage { registerModel | characterPicker = True } }, Cmd.none )

        ( UsernameAlreadyExists, RegisterPage registerModel ) ->
            ( { model | page = RegisterPage { registerModel | failed = True } }, Cmd.none )

        ( UpdateOtherPlayer username character, GamePage memory ) ->
            ( { model
                | page =
                    GamePage <|
                        { memory
                            | others =
                                memory.others
                                    |> Dict.update username
                                        (\prev ->
                                            let
                                                -- the start time is on the sender's clock, so start it on ours.
                                                -- (nothing else changes during an emote, so an update carrying one means it just started)
                                                emote =
                                                    Maybe.map (\( e, _ ) -> ( e, memory.time.now )) character.emote
                                            in
                                            Just ( { character | emote = emote }, Maybe.unwrap character.coords (Tuple.first >> .coords) prev )
                                        )
                        }
              }
            , Cmd.none
            )

        ( UpdateAnimals seen, GamePage game ) ->
            -- keep drawing each one where it was, and let it walk to its new position
            ( { model
                | page =
                    GamePage
                        { game
                            | animals =
                                seen
                                    |> List.map
                                        (\( id, char ) ->
                                            ( id
                                            , ( char, Dict.get id game.animals |> Maybe.unwrap char.coords Tuple.second )
                                            )
                                        )
                                    |> Dict.fromList
                        }
              }
            , Cmd.none
            )

        ( ChunksCleared, GamePage game ) ->
            -- the next tick requests the chunks around the player again
            ( { model | page = GamePage { game | chunks = Dict.empty } }, Cmd.none )

        ( ChunkResponse x y chunk, GamePage game ) ->
            ( { model
                | page =
                    GamePage { game | chunks = Dict.insert ( x, y ) (Done (World.dropEmptyLayers chunk)) game.chunks }
              }
            , Cmd.none
            )

        ( GotMessage message, GamePage game ) ->
            ( { model
                | page =
                    GamePage
                        (GamePage.addBubble message
                            { game
                                | messages = ( game.messageI, message ) :: game.messages |> List.take 10
                                , messageI = game.messageI + 1
                            }
                        )
              }
            , Process.sleep 30000 |> Task.perform (\_ -> GameMsg (RemoveMessage game.messageI))
            )

        ( OtherLoggedIn username, GamePage game ) ->
            ( { model
                | page =
                    GamePage
                        { game
                            | messages = ( game.messageI, SystemMessage (username ++ " logged in") ) :: game.messages |> List.take 10
                            , messageI = game.messageI + 1
                        }
              }
            , Process.sleep 30000 |> Task.perform (\_ -> GameMsg (RemoveMessage game.messageI))
            )

        _ ->
            ( model, Cmd.none )


view : FrontendModel -> Html FrontendMsg
view model =
    main_ []
        [ if model.showCredits then
            -- instead of the page, so the start menu doesn't show through
            modal (Just ToggleCredits)
                [ Credits.view
                , Button.secondary
                    { action = Enabled ToggleCredits
                    , text = "Back"
                    , icon = Just Solid.arrowLeft
                    , attrs = []
                    }
                ]

          else
            case model.page of
                LoginPage loginmodel ->
                    LoginPage.view loginmodel |> Html.map LoginMsg

                RegisterPage regmodel ->
                    RegisterPage.view regmodel |> Html.map RegisterMsg

                GamePage gamemodel ->
                    GamePage.view GameMsg [ muteButton model ] gamemodel

                StartPage ->
                    startView

                Connecting ->
                    text ""
        , Music.player { track = model.music, muted = model.muted, ended = TrackEnded }
        , case model.page of
            GamePage _ ->
                -- the game page shows it with its own buttons
                text ""

            _ ->
                muteButton model
        ]


muteButton : FrontendModel -> Html FrontendMsg
muteButton model =
    button
        [ class "uiButton muteButton"
        , onClick ToggleMute
        , title
            (if model.muted then
                "Unmute sound"

             else
                "Mute sound"
            )
        ]
        [ Icon.view []
            (if model.muted then
                Solid.volumeMute

             else
                Solid.volumeUp
            )
        ]


startView : Html FrontendMsg
startView =
    modal Nothing
        [ Button.primary
            { action = Enabled GotoLogin
            , text = "Log in"
            , icon = Just Solid.signInAlt
            , attrs = []
            }
        , Button.primary
            { action = Enabled GotoRegister
            , text = "Register"
            , icon = Just Solid.userPlus
            , attrs = []
            }
        , Button.secondary
            { action = Enabled ToggleCredits
            , text = "Credits"
            , icon = Just Solid.info
            , attrs = []
            }
        ]
