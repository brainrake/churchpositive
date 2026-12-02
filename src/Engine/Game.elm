module Engine.Game exposing
    ( CathedralState(..)
    , ClaimOutcome
    , Game
    , Outcome
    , Phase(..)
    , Result(..)
    , canPlace
    , currentSide
    , evaluateClaims
    , hasLegalMove
    , init
    , legalMoves
    , other
    , place
    , score
    , winner
    )

import Dict exposing (Dict)
import Engine.Coord as Coord exposing (Coord)
import Engine.Piece as Piece exposing (Kind(..), Move, PlacedPiece, Side(..))
import Set exposing (Set)


type Phase
    = CathedralPhase
    | Play
    | Over


type CathedralState
    = InHand
    | Placed
    | Captured


type Result
    = Win Side
    | Draw


type alias Hands =
    { light : List Kind
    , dark : List Kind
    }


type alias Game =
    { board : Dict Int PlacedPiece
    , territory : Dict Int Side
    , hands : Hands
    , turn : Side
    , phase : Phase
    , firstBuild : { light : Bool, dark : Bool }
    , cathedral : CathedralState
    , passes : Int
    , nextId : Int
    , lastPlaced : Maybe Int
    , moveCount : Int
    , events : List String
    }


type alias ClaimOutcome =
    { claimed : List Coord
    , captured : List PlacedPiece
    , cathedralCaptured : Bool
    }


type alias Outcome =
    ClaimOutcome


emptyOutcome : ClaimOutcome
emptyOutcome =
    { claimed = [], captured = [], cathedralCaptured = False }


init : Game
init =
    { board = Dict.empty
    , territory = Dict.empty
    , hands = { light = Piece.inventory, dark = Piece.inventory }
    , turn = Light
    , phase = CathedralPhase
    , firstBuild = { light = False, dark = False }
    , cathedral = InHand
    , passes = 0
    , nextId = 1
    , lastPlaced = Nothing
    , moveCount = 0
    , events = []
    }


other : Side -> Side
other side =
    case side of
        Light ->
            Dark

        Dark ->
            Light


currentSide : Game -> Side
currentSide game =
    if game.phase == CathedralPhase then
        Light

    else
        game.turn


handFor : Side -> Hands -> List Kind
handFor side hands =
    case side of
        Light ->
            hands.light

        Dark ->
            hands.dark


setHand : Side -> List Kind -> Hands -> Hands
setHand side hand hands =
    case side of
        Light ->
            { hands | light = hand }

        Dark ->
            { hands | dark = hand }


firstBuildFor : Side -> { light : Bool, dark : Bool } -> Bool
firstBuildFor side flags =
    case side of
        Light ->
            flags.light

        Dark ->
            flags.dark


setFirstBuild : Side -> Bool -> { light : Bool, dark : Bool } -> { light : Bool, dark : Bool }
setFirstBuild side value flags =
    case side of
        Light ->
            { flags | light = value }

        Dark ->
            { flags | dark = value }


removeOne : Kind -> List Kind -> List Kind
removeOne kind hand =
    case hand of
        [] ->
            []

        first :: rest ->
            if first == kind then
                rest

            else
                first :: removeOne kind rest


uniqueKinds : List Kind -> List Kind
uniqueKinds hand =
    List.foldl
        (\kind kinds ->
            if List.member kind kinds then
                kinds

            else
                kinds ++ [ kind ]
        )
        []
        hand


placementFits : Game -> Side -> Maybe Piece.Orientation -> List Coord -> Bool
placementFits game side orientation cells =
    case orientation of
        Nothing ->
            False

        Just _ ->
            List.all
                (\cell ->
                    Coord.inBounds cell
                        && Dict.get (Coord.cellIndex cell) game.board
                        == Nothing
                        && Dict.get (Coord.cellIndex cell) game.territory
                        /= Just (other side)
                )
                cells


canPlace : Game -> Move -> Bool
canPlace game move =
    case game.phase of
        Over ->
            False

        CathedralPhase ->
            move.kind
                == Cathedral
                && game.cathedral
                == InHand
                && game.turn
                == Light
                && placementFits game Light (Piece.orientationAt Nothing move) (Piece.moveCells Nothing move)

        Play ->
            let
                side =
                    game.turn
            in
            move.kind
                /= Cathedral
                && List.member move.kind (handFor side game.hands)
                && placementFits game side (Piece.orientationAt (Just side) move) (Piece.moveCells (Just side) move)


enumerate : Game -> Side -> Kind -> List Move
enumerate game side kind =
    Piece.orientationsFor
        (if kind == Cathedral then
            Nothing

         else
            Just side
        )
        kind
        |> List.indexedMap (\rotation orientation -> ( rotation, orientation ))
        |> List.concatMap
            (\( rotation, orientation ) ->
                List.concatMap
                    (\y ->
                        List.map
                            (\x -> { kind = kind, rotation = rotation, x = x, y = y })
                            (List.range 0 (10 - orientation.width))
                    )
                    (List.range 0 (10 - orientation.height))
            )
        |> List.filter (canPlace game)


legalMoves : Game -> List Move
legalMoves game =
    case game.phase of
        Over ->
            []

        CathedralPhase ->
            if game.cathedral == InHand && game.turn == Light then
                enumerate game Light Cathedral

            else
                []

        Play ->
            let
                side =
                    game.turn
            in
            List.concatMap (enumerate game side) (uniqueKinds (handFor side game.hands))


hasLegalMove : Game -> Bool
hasLegalMove game =
    not (List.isEmpty (legalMoves game))


score : Game -> { light : Int, dark : Int }
score game =
    let
        handArea hand =
            List.foldl (\kind total -> total + Piece.area kind) 0 hand
    in
    { light = handArea game.hands.light
    , dark = handArea game.hands.dark
    }


winner : Game -> Maybe Result
winner game =
    if game.phase /= Over then
        Nothing

    else
        let
            result =
                score game
        in
        if result.light == result.dark then
            Just Draw

        else if result.light < result.dark then
            Just (Win Light)

        else
            Just (Win Dark)


claimEvent : Side -> Int -> String
claimEvent side count =
    Piece.sideName side
        ++ " claims "
        ++ String.fromInt count
        ++ (if count == 1 then
                " square."

            else
                " squares."
           )


capture : Side -> Game -> Int -> ClaimOutcome -> ( Game, ClaimOutcome )
capture side game id outcome =
    case Dict.values game.board |> List.filter (\piece -> piece.id == id) |> List.head of
        Nothing ->
            ( game, outcome )

        Just piece ->
            let
                board2 =
                    Dict.filter (\_ placed -> placed.id /= id) game.board

                ( game2, outcome2, event ) =
                    if piece.kind == Cathedral then
                        ( { game | board = board2, cathedral = Captured }
                        , { outcome | cathedralCaptured = True }
                        , "The Cathedral is captured."
                        )

                    else
                        case piece.side of
                            Just owner ->
                                let
                                    hands2 =
                                        setHand owner (piece.kind :: handFor owner game.hands) game.hands
                                in
                                ( { game | board = board2, hands = hands2 }
                                , { outcome | captured = piece :: outcome.captured }
                                , Piece.sideName side
                                    ++ " captures the "
                                    ++ Piece.sideName owner
                                    ++ " "
                                    ++ Piece.name piece.kind
                                    ++ "."
                                )

                            Nothing ->
                                ( { game | board = board2 }, outcome, "" )
            in
            ( { game2 | events = event :: game2.events }, outcome2 )


handleComponent : Side -> Game -> List Int -> Set Int -> ClaimOutcome -> ( Game, ClaimOutcome )
handleComponent side game component enemies outcome =
    if Set.size enemies > 1 then
        ( game, outcome )

    else
        let
            ( gameCaptured, outcomeCaptured ) =
                case Set.toList enemies of
                    [ id ] ->
                        capture side game id outcome

                    _ ->
                        ( game, outcome )

            newCells =
                List.filter
                    (\cell -> Dict.get cell gameCaptured.territory /= Just side)
                    component

            territory2 =
                List.foldl (\cell territory -> Dict.insert cell side territory) gameCaptured.territory component

            gameClaimed =
                { gameCaptured | territory = territory2 }

            outcomeClaimed =
                { outcomeCaptured
                    | claimed =
                        outcomeCaptured.claimed
                            ++ List.map Coord.coordFromIndex newCells
                }

            gameWithEvent =
                if List.isEmpty newCells then
                    gameClaimed

                else
                    { gameClaimed
                        | events =
                            claimEvent side (List.length newCells) :: gameClaimed.events
                    }
        in
        ( gameWithEvent, outcomeClaimed )


floodComponent : Game -> Side -> Set Int -> Int -> ( Set Int, List Int, Set Int )
floodComponent game side visited start =
    let
        loop stack visitedAcc component enemies =
            case stack of
                [] ->
                    ( visitedAcc, component, enemies )

                cell :: rest ->
                    let
                        enemies2 =
                            case Dict.get cell game.board of
                                Just piece ->
                                    if piece.side == Just side then
                                        enemies

                                    else
                                        Set.insert piece.id enemies

                                Nothing ->
                                    enemies

                        neighbours =
                            Coord.neighbours8 (Coord.coordFromIndex cell)
                                |> List.map Coord.cellIndex
                                |> List.filter (\neighbour -> not (Set.member neighbour visitedAcc))

                        visitedAcc2 =
                            List.foldl Set.insert visitedAcc neighbours
                    in
                    loop (neighbours ++ rest) visitedAcc2 (cell :: component) enemies2
    in
    loop [ start ] (Set.insert start visited) [] Set.empty


claimFrom : Int -> Side -> Game -> Set Int -> ClaimOutcome -> ( Game, ClaimOutcome )
claimFrom index side game visited outcome =
    if index >= Coord.boardSize * Coord.boardSize then
        ( game, outcome )

    else if Set.member index visited then
        claimFrom (index + 1) side game visited outcome

    else
        let
            ( visited2, component, enemies ) =
                floodComponent game side visited index

            ( game2, outcome2 ) =
                handleComponent side game component enemies outcome
        in
        claimFrom (index + 1) side game2 visited2 outcome2


evaluateClaims : Side -> Game -> ( Game, ClaimOutcome )
evaluateClaims side game =
    let
        moverCells =
            Dict.keys game.board
                |> List.filter
                    (\cell ->
                        case Dict.get cell game.board of
                            Just piece ->
                                piece.side == Just side

                            Nothing ->
                                False
                    )
                |> Set.fromList
    in
    claimFrom 0 side game moverCells emptyOutcome


finish : Game -> Game
finish game =
    let
        result =
            score game

        event =
            if result.light == result.dark then
                "Game over — drawn, "
                    ++ String.fromInt result.light
                    ++ " unplaced squares each."

            else if result.light < result.dark then
                "Game over — Light wins ("
                    ++ String.fromInt result.light
                    ++ " vs "
                    ++ String.fromInt result.dark
                    ++ " unplaced squares)."

            else
                "Game over — Dark wins ("
                    ++ String.fromInt result.light
                    ++ " vs "
                    ++ String.fromInt result.dark
                    ++ " unplaced squares)."
    in
    { game | phase = Over, events = event :: game.events }


settle : Game -> Game
settle game =
    if game.phase /= Play then
        game

    else if hasLegalMove game then
        game

    else
        let
            passes =
                game.passes + 1

            event =
                Piece.sideName game.turn ++ " has no legal move and passes."

            game1 =
                { game | passes = passes, events = event :: game.events }
        in
        if passes >= 2 then
            finish game1

        else
            settle { game1 | turn = other game.turn }


place : Move -> Game -> Maybe ( Game, Outcome )
place move game =
    if not (canPlace game move) then
        Nothing

    else
        let
            side =
                currentSide game

            orientationSide =
                if move.kind == Cathedral then
                    Nothing

                else
                    Just side

            cells =
                Piece.moveCells orientationSide move

            id =
                if move.kind == Cathedral then
                    0

                else
                    game.nextId

            piece =
                { id = id
                , kind = move.kind
                , side =
                    if move.kind == Cathedral then
                        Nothing

                    else
                        Just side
                }

            board2 =
                List.foldl
                    (\cell board -> Dict.insert (Coord.cellIndex cell) piece board)
                    game.board
                    cells

            placementEvent =
                Piece.sideName side ++ " places the " ++ Piece.name move.kind ++ "."

            base =
                { game
                    | board = board2
                    , nextId =
                        if move.kind == Cathedral then
                            game.nextId

                        else
                            game.nextId + 1
                    , lastPlaced = Just id
                    , moveCount = game.moveCount + 1
                    , passes = 0
                    , events = placementEvent :: game.events
                }
        in
        if move.kind == Cathedral then
            let
                after =
                    { base
                        | phase = Play
                        , turn = Dark
                        , cathedral = Placed
                    }
            in
            Just ( settle after, emptyOutcome )

        else
            let
                first =
                    not (firstBuildFor side game.firstBuild)

                hands2 =
                    setHand side (removeOne move.kind (handFor side game.hands)) game.hands

                firstBuild2 =
                    setFirstBuild side True game.firstBuild

                afterPlace =
                    { base
                        | hands = hands2
                        , firstBuild = firstBuild2
                        , turn = other side
                    }

                ( afterClaims, outcome ) =
                    if first then
                        ( afterPlace, emptyOutcome )

                    else
                        evaluateClaims side afterPlace
            in
            Just ( settle afterClaims, outcome )
