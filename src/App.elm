module App exposing
    ( Model
    , Msg(..)
    , init
    , subscriptions
    , update
    )

import Browser.Events
import Engine.Coord as Coord
import Engine.Game as Game exposing (Game, Phase(..))
import Engine.Piece as Piece exposing (Kind(..), Side(..))
import Json.Decode as Decode
import Platform.Cmd as Cmd exposing (Cmd)
import Platform.Sub exposing (Sub)


type alias Model =
    { game : Game
    , selected : Maybe Kind
    , rotation : Int
    , hover : Maybe Coord.Coord
    , history : List Game
    , showRules : Bool
    , notice : Maybe String
    , resultDismissed : Bool
    }


type Msg
    = Select Kind
    | SelectCathedral
    | Rotate
    | Undo
    | NewGame
    | OpenRules
    | CloseRules
    | DismissResult
    | ClickedCell Int Int
    | HoverCell Int Int
    | ClearHover
    | KeyPressed String


initialModel : Model
initialModel =
    { game = Game.init
    , selected = Just Cathedral
    , rotation = 0
    , hover = Nothing
    , history = []
    , showRules = False
    , notice = Nothing
    , resultDismissed = False
    }


init : () -> ( Model, Cmd Msg )
init _ =
    ( initialModel, Cmd.none )


subscriptions : Model -> Sub Msg
subscriptions _ =
    Browser.Events.onKeyDown
        (Decode.map KeyPressed (Decode.field "key" Decode.string))


rotateSelection : Model -> Model
rotateSelection model =
    case model.selected of
        Nothing ->
            model

        Just kind ->
            let
                side =
                    Game.currentSide model.game

                orientationSide =
                    if kind == Cathedral then
                        Nothing

                    else
                        Just side

                count =
                    List.length (Piece.orientationsFor orientationSide kind)
            in
            if count <= 1 then
                { model | notice = Just "This building looks the same in every direction." }

            else
                { model | rotation = modBy count (model.rotation + 1), notice = Nothing }


undo : Model -> Model
undo model =
    case model.history of
        [] ->
            model

        previous :: rest ->
            { model
                | game = previous
                , history = rest
                , selected =
                    if previous.phase == CathedralPhase then
                        Just Cathedral

                    else
                        Nothing
                , rotation = 0
                , hover = Nothing
                , notice = Nothing
                , showRules = False
                , resultDismissed = False
            }


attemptPlace : Int -> Int -> Model -> Model
attemptPlace cellX cellY model =
    case model.selected of
        Nothing ->
            { model | notice = Just "Choose a building from your court first." }

        Just kind ->
            let
                side =
                    Game.currentSide model.game

                orientationSide =
                    if kind == Cathedral then
                        Nothing

                    else
                        Just side

                move0 =
                    { kind = kind, rotation = model.rotation, x = 0, y = 0 }
            in
            case Piece.orientationAt orientationSide move0 of
                Nothing ->
                    model

                Just orientation ->
                    let
                        move =
                            { move0
                                | x = cellX - (orientation.width // 2)
                                , y = cellY - (orientation.height // 2)
                            }
                    in
                    case Game.place move model.game of
                        Nothing ->
                            { model | notice = Just "That building does not fit there." }

                        Just ( game2, _ ) ->
                            { model
                                | game = game2
                                , history = model.game :: model.history
                                , selected = Nothing
                                , rotation = 0
                                , hover = Nothing
                                , notice = Nothing
                                , resultDismissed = False
                            }


update : Msg -> Model -> ( Model, Cmd Msg )
update msg model =
    case msg of
        Select kind ->
            if model.game.phase /= Play then
                ( model, Cmd.none )

            else
                let
                    side =
                        model.game.turn

                    hand =
                        case side of
                            Light ->
                                model.game.hands.light

                            Dark ->
                                model.game.hands.dark
                in
                if not (List.member kind hand) then
                    ( model, Cmd.none )

                else
                    ( { model
                        | selected =
                            if model.selected == Just kind then
                                Nothing

                            else
                                Just kind
                        , rotation = 0
                        , notice = Nothing
                      }
                    , Cmd.none
                    )

        SelectCathedral ->
            if model.game.phase == CathedralPhase then
                ( { model | selected = Just Cathedral, rotation = 0, notice = Nothing }, Cmd.none )

            else
                ( model, Cmd.none )

        Rotate ->
            ( rotateSelection model, Cmd.none )

        Undo ->
            ( undo model, Cmd.none )

        NewGame ->
            ( initialModel, Cmd.none )

        OpenRules ->
            ( { model | showRules = True }, Cmd.none )

        CloseRules ->
            ( { model | showRules = False }, Cmd.none )

        DismissResult ->
            ( { model | resultDismissed = True }, Cmd.none )

        ClickedCell x y ->
            if model.game.phase == Over then
                ( model, Cmd.none )

            else
                ( attemptPlace x y model, Cmd.none )

        HoverCell x y ->
            ( { model | hover = Just ( x, y ) }, Cmd.none )

        ClearHover ->
            ( { model | hover = Nothing }, Cmd.none )

        KeyPressed key ->
            let
                resultOpen =
                    model.game.phase == Over && not model.resultDismissed
            in
            if model.showRules then
                if key == "Escape" then
                    ( { model | showRules = False }, Cmd.none )

                else
                    ( model, Cmd.none )

            else if resultOpen then
                if key == "Escape" then
                    ( { model | resultDismissed = True }, Cmd.none )

                else
                    ( model, Cmd.none )

            else
                case key of
                    "r" ->
                        ( rotateSelection model, Cmd.none )

                    "R" ->
                        ( rotateSelection model, Cmd.none )

                    "u" ->
                        ( undo model, Cmd.none )

                    "U" ->
                        ( undo model, Cmd.none )

                    "Escape" ->
                        ( { model | selected = Nothing, notice = Nothing }, Cmd.none )

                    _ ->
                        ( model, Cmd.none )
