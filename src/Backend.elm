module Backend exposing (app)

import Account exposing (Account)
import Animal
import Character exposing (Character)
import Chunk
import Dict
import Env
import Lamdera exposing (ClientId, SessionId)
import List.Extra as List
import Random
import Set
import Task
import Time
import Types exposing (..)
import World


app =
    Lamdera.backend
        { init = init
        , update = update
        , subscriptions =
            \_ ->
                Sub.batch
                    [ Lamdera.onConnect ClientConnected
                    , Time.every Animal.tickTime AnimalTick
                    ]
        , updateFromFrontend = updateFromFrontend
        }


init : ( BackendModel, Cmd BackendMsg )
init =
    ( { accounts = []
      , chunks = Dict.empty
      , sessions = Dict.empty
      , animals = Dict.empty
      , seed = Random.initialSeed 0
      }
    , Cmd.none
    )


update : BackendMsg -> BackendModel -> ( BackendModel, Cmd BackendMsg )
update msg model =
    case msg of
        BNoop ->
            ( model, Cmd.none )

        PregenerateChunks [] ->
            ( model, Cmd.none )

        PregenerateChunks (( x, y ) :: rest) ->
            -- one chunk per message, so player messages get handled in between
            ( if Dict.member ( x, y ) model.chunks then
                model

              else
                addChunk x y (World.generateChunk x y) model
            , pregenerate rest
            )

        AnimalTick posix ->
            animalTick (Time.posixToMillis posix) model

        SpawnAllAnimals ->
            ( { model
                | animals =
                    model.chunks
                        |> Dict.keys
                        |> List.concatMap (Animal.spawn (\coords -> Dict.get coords model.chunks))
                        |> Dict.fromList
              }
            , Cmd.none
            )

        ClientConnected sessionId clientId ->
            -- log the browser back in if it has logged in before (the session is a 30 day cookie)
            case
                Dict.get sessionId model.sessions
                    |> Maybe.andThen (\username -> List.find (\a -> a.username == username) model.accounts)
            of
                Just account ->
                    logIn sessionId clientId account model

                Nothing ->
                    ( model, Lamdera.sendToFrontend clientId NotLoggedIn )


{-| Connect the account to this client and remember the session, then send the
account to the client and tell everyone else. Adds the account if it's new.
-}
logIn : SessionId -> ClientId -> Account -> BackendModel -> ( BackendModel, Cmd BackendMsg )
logIn sessionId clientId account model =
    let
        account_ =
            { account | loggedIn = Just clientId }

        isThis a =
            a.username == account.username

        others =
            model.accounts
                |> List.filterMap
                    (\a ->
                        if a.loggedIn == Nothing || isThis a then
                            Nothing

                        else
                            Just ( a.username, a.character )
                    )
                |> Dict.fromList

        notifyOthers =
            model.accounts
                |> List.filter (not << isThis)
                |> List.filterMap .loggedIn
                |> List.map (\id -> Lamdera.sendToFrontend id (OtherLoggedIn account.username))
    in
    ( { model
        | accounts =
            if List.any isThis model.accounts then
                List.setIf isThis account_ model.accounts

            else
                account_ :: model.accounts
        , sessions = Dict.insert sessionId account.username model.sessions
      }
    , Cmd.batch (Lamdera.sendToFrontend clientId (LoggedIn account_ others) :: notifyOthers)
    )


updateFromFrontend : SessionId -> ClientId -> ToBackend -> BackendModel -> ( BackendModel, Cmd BackendMsg )
updateFromFrontend sessionId clientId msg model =
    case msg of
        CreateAccount username passwordHash skin ->
            if List.any (\a -> a.username == username) model.accounts then
                ( model, Lamdera.sendToFrontend clientId UsernameAlreadyExists )

            else
                case Character.create skin of
                    Just character ->
                        logIn sessionId
                            clientId
                            { username = username
                            , passwordHash = passwordHash
                            , character = character
                            , loggedIn = Nothing
                            }
                            model

                    Nothing ->
                        ( model, Cmd.none )

        Login username passwordHash ->
            case List.find (\a -> a.username == username && a.passwordHash == passwordHash) model.accounts of
                Just account ->
                    logIn sessionId clientId account model

                Nothing ->
                    ( model, Lamdera.sendToFrontend clientId WrongUsernameOrPassword )

        UpdatePlayer character ->
            case List.find (\a -> a.loggedIn == Just clientId) model.accounts of
                Just account ->
                    ( { model
                        | accounts =
                            List.setIf (\a -> a.loggedIn == Just clientId)
                                { account | character = character }
                                model.accounts
                      }
                    , model.accounts
                        |> List.filterMap .loggedIn
                        |> List.filter (\id -> id /= clientId)
                        |> List.map (\id -> Lamdera.sendToFrontend id (UpdateOtherPlayer account.username character))
                        |> Cmd.batch
                    )

                Nothing ->
                    ( model, Cmd.none )

        CheckName username ->
            let
                exists =
                    List.any (\a -> a.username == username) model.accounts
            in
            ( model, Lamdera.sendToFrontend clientId (CheckNameResponse exists) )

        GetChunk x y ->
            case Dict.get ( x, y ) model.chunks of
                Just chunk ->
                    ( model
                    , Cmd.batch
                        [ Lamdera.sendToFrontend clientId (ChunkResponse x y chunk)
                        , pregenerate (missingNeighbors x y model)
                        ]
                    )

                Nothing ->
                    let
                        chunk =
                            World.generateChunk x y
                    in
                    ( addChunk x y chunk model
                    , Cmd.batch
                        [ Lamdera.sendToFrontend clientId (ChunkResponse x y chunk)
                        , pregenerate (missingNeighbors x y model)
                        ]
                    )

        ClearAllChunks ->
            -- the dev only "Regenerate the world" button: drop the saved chunks so
            -- they're generated again with the current generator
            case Env.mode of
                Env.Development ->
                    ( { model | chunks = Dict.empty, animals = Dict.empty }
                    , model.accounts
                        |> List.filterMap .loggedIn
                        |> List.map (\id -> Lamdera.sendToFrontend id ChunksCleared)
                        |> Cmd.batch
                    )

                Env.Production ->
                    ( model, Cmd.none )

        SendMessage message ->
            ( model
            , case List.find (\a -> a.loggedIn == Just clientId) model.accounts of
                Just sender ->
                    model.accounts
                        |> List.filterMap .loggedIn
                        |> List.map
                            (\id ->
                                Lamdera.sendToFrontend id <|
                                    GotMessage <|
                                        UserMessage
                                            { username = sender.username
                                            , skin = sender.character.skin
                                            , message = message
                                            }
                            )
                        |> Cmd.batch

                Nothing ->
                    Cmd.none
            )


{-| Save a newly generated chunk, and the animals it gets
-}
addChunk : Int -> Int -> Chunk.Chunk -> BackendModel -> BackendModel
addChunk x y chunk model =
    let
        chunks =
            Dict.insert ( x, y ) chunk model.chunks
    in
    { model
        | chunks = chunks
        , animals =
            Animal.spawn (\coords -> Dict.get coords chunks) ( x, y )
                |> List.foldl (\( id, animal ) -> Dict.insert id animal) model.animals
    }


{-| Move the animals in the chunks players have loaded, and send each player the
animals near them. The rest stay where they are until someone comes by.
-}
animalTick : Int -> BackendModel -> ( BackendModel, Cmd BackendMsg )
animalTick now model =
    let
        online =
            List.filter (\a -> a.loggedIn /= Nothing) model.accounts

        players =
            List.map (\a -> { username = a.username, coords = a.character.coords }) online

        active =
            online
                |> List.concatMap (.character >> .coords >> World.chunksAround)
                |> Set.fromList

        isActive animal =
            Set.member (World.chunkAt animal.char.coords) active

        ( animals, seed ) =
            Dict.foldl
                (\id animal ( acc, s ) ->
                    if isActive animal then
                        Animal.tick (\coords -> Dict.get coords model.chunks) now players animal s
                            |> Tuple.mapFirst (\a -> Dict.insert id a acc)

                    else
                        ( acc, s )
                )
                ( model.animals, model.seed )
                model.animals

        nearby account =
            let
                around =
                    Set.fromList (World.chunksAround account.character.coords)
            in
            animals
                |> Dict.filter (\_ animal -> Set.member (World.chunkAt animal.char.coords) around)
                |> Dict.toList
                |> List.map (Tuple.mapSecond .char)
    in
    ( { model | animals = animals, seed = seed }
    , online
        |> List.filterMap (\a -> a.loggedIn |> Maybe.map (\id -> Lamdera.sendToFrontend id (UpdateAnimals (nearby a))))
        |> Cmd.batch
    )


{-| The chunks around a requested one that haven't been generated yet. Generating
them ahead of time means they're ready by the time a player walks into them, so
they pop in sooner.
-}
missingNeighbors : Int -> Int -> BackendModel -> List ( Int, Int )
missingNeighbors x y model =
    List.range (x - 1) (x + 1)
        |> List.concatMap (\nx -> List.range (y - 1) (y + 1) |> List.map (Tuple.pair nx))
        |> List.filter (\coords -> coords /= ( x, y ) && not (Dict.member coords model.chunks))


{-| Generate the given chunks one at a time, each in its own update
-}
pregenerate : List ( Int, Int ) -> Cmd BackendMsg
pregenerate chunks =
    if List.isEmpty chunks then
        Cmd.none

    else
        Task.perform (\_ -> PregenerateChunks chunks) (Task.succeed ())
