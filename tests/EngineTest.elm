module EngineTest exposing (suite)

import Dict
import Engine.Coord as Coord exposing (Coord)
import Engine.Game as Game exposing (CathedralState(..), Game, Outcome, Phase(..), Result(..))
import Engine.Piece as Piece exposing (Kind(..), Move, Side(..))
import Expect
import String
import Test exposing (Test, describe, test)


startWithCathedral : Game
startWithCathedral =
    case Game.place { kind = Cathedral, rotation = 0, x = 6, y = 6 } Game.init of
        Just ( game, _ ) ->
            game

        Nothing ->
            Game.init


moveCovering : Game -> Kind -> List Coord -> Maybe Move
moveCovering game kind required =
    let
        side =
            Game.currentSide game

        orientationSide =
            if kind == Cathedral then
                Nothing

            else
                Just side
    in
    Game.legalMoves game
        |> List.filter (\move -> move.kind == kind)
        |> List.filter
            (\move ->
                List.all
                    (\requiredCell ->
                        List.member requiredCell (Piece.moveCells orientationSide move)
                    )
                    required
            )
        |> List.head


placeCovering : Game -> Kind -> List Coord -> Maybe Game
placeCovering game kind required =
    moveCovering game kind required
        |> Maybe.andThen (\move -> Game.place move game)
        |> Maybe.map Tuple.first


placeOutcome : Game -> Kind -> List Coord -> Maybe ( Game, Outcome )
placeOutcome game kind required =
    moveCovering game kind required
        |> Maybe.andThen (\move -> Game.place move game)


anyMoveIn : Game -> (Coord -> Bool) -> Maybe Game
anyMoveIn game predicate =
    let
        side =
            Game.currentSide game
    in
    Game.legalMoves game
        |> List.filter (\move -> move.kind /= Cathedral)
        |> List.filter
            (\move -> List.all predicate (Piece.moveCells (Just side) move))
        |> List.head
        |> Maybe.andThen (\move -> Game.place move game)
        |> Maybe.map Tuple.first


andThenPlace : Maybe Game -> Kind -> List Coord -> Maybe Game
andThenPlace maybeGame kind cells =
    maybeGame
        |> Maybe.andThen (\game -> placeCovering game kind cells)


orientationSignature : Maybe Side -> Kind -> String
orientationSignature side kind =
    Piece.orientationsFor side kind
        |> List.map
            (\orientation ->
                orientation.cells
                    |> List.map (\( x, y ) -> String.fromInt x ++ "," ++ String.fromInt y)
                    |> String.join ";"
            )
        |> String.join "|"


suite : Test
suite =
    describe "Cathedral"
        [ describe "pieces"
            [ test "the 1978 inventory tiles the city exactly" <|
                \_ ->
                    Expect.all
                        [ \_ -> Expect.equal 14 (List.length Piece.inventory)
                        , \_ ->
                            Expect.equal 47
                                (List.foldl (\kind total -> total + Piece.area kind) 0 Piece.inventory)
                        , \_ -> Expect.equal 6 (Piece.area Cathedral)
                        , \_ ->
                            Expect.equal 100
                                (2
                                    * List.foldl (\kind total -> total + Piece.area kind) 0 Piece.inventory
                                    + Piece.area Cathedral
                                )
                        ]
                        ()
            , test "symmetric rotations are deduplicated" <|
                \_ ->
                    Expect.all
                        [ \_ -> Expect.equal 1 (List.length (Piece.orientationsFor (Just Light) Tavern))
                        , \_ -> Expect.equal 1 (List.length (Piece.orientationsFor (Just Light) Square))
                        , \_ -> Expect.equal 2 (List.length (Piece.orientationsFor (Just Light) Stable))
                        , \_ -> Expect.equal 2 (List.length (Piece.orientationsFor (Just Light) Bridge))
                        , \_ -> Expect.equal 4 (List.length (Piece.orientationsFor (Just Light) Inn))
                        , \_ -> Expect.equal 4 (List.length (Piece.orientationsFor Nothing Cathedral))
                        ]
                        ()
            , test "only the dark Abbey and Academy are mirrored" <|
                \_ ->
                    Expect.all
                        [ \_ ->
                            Expect.notEqual
                                (orientationSignature (Just Light) Abbey)
                                (orientationSignature (Just Dark) Abbey)
                        , \_ ->
                            Expect.notEqual
                                (orientationSignature (Just Light) Academy)
                                (orientationSignature (Just Dark) Academy)
                        , \_ ->
                            Expect.equal
                                (orientationSignature (Just Light) Manor)
                                (orientationSignature (Just Dark) Manor)
                        , \_ ->
                            Expect.equal
                                (orientationSignature (Just Light) Tower)
                                (orientationSignature (Just Dark) Tower)
                        , \_ ->
                            Expect.equal
                                (orientationSignature (Just Light) Castle)
                                (orientationSignature (Just Dark) Castle)
                        ]
                        ()
            ]
        , describe "opening"
            [ test "light places the Cathedral and dark builds first" <|
                \_ ->
                    Expect.all
                        [ \_ -> Expect.equal 224 (List.length (Game.legalMoves Game.init))
                        , \_ ->
                            Expect.equal Nothing
                                (Game.place { kind = Tavern, rotation = 0, x = 0, y = 0 } Game.init)
                        ]
                        ()
            , test "placing the Cathedral moves to the build phase" <|
                \_ ->
                    case Game.place { kind = Cathedral, rotation = 0, x = 6, y = 6 } Game.init of
                        Nothing ->
                            Expect.fail "cathedral placement should be legal"

                        Just ( game, _ ) ->
                            Expect.all
                                [ \_ -> Expect.equal Play game.phase
                                , \_ -> Expect.equal Dark game.turn
                                , \_ -> Expect.equal Placed game.cathedral
                                , \_ -> Expect.equal 6 (Dict.size game.board)
                                , \_ -> Expect.equal (Just 0) game.lastPlaced
                                ]
                                ()
            ]
        , describe "claims and captures"
            [ test "no territory is granted on either first building move" <|
                \_ ->
                    let
                        afterDark =
                            placeCovering startWithCathedral Stable [ ( 1, 0 ), ( 1, 1 ) ]

                        afterLight =
                            andThenPlace afterDark Tavern [ ( 9, 9 ) ]
                    in
                    case afterLight of
                        Nothing ->
                            Expect.fail "sequence should be legal"

                        Just game ->
                            Expect.all
                                [ \_ -> Expect.equal True game.firstBuild.dark
                                , \_ -> Expect.equal True game.firstBuild.light
                                , \_ -> Expect.equal 0 (Dict.size game.territory)
                                ]
                                ()
            , test "claims a wall-to-wall corner" <|
                \_ ->
                    let
                        game =
                            startWithCathedral
                                |> (\g -> placeCovering g Stable [ ( 1, 0 ), ( 1, 1 ) ])
                                |> (\g -> andThenPlace g Tavern [ ( 9, 9 ) ])
                                |> (\g -> andThenPlace g Tavern [ ( 0, 1 ) ])
                    in
                    case game of
                        Nothing ->
                            Expect.fail "sequence should be legal"

                        Just claimed ->
                            Expect.all
                                [ \_ -> Expect.equal (Just Dark) (Dict.get 0 claimed.territory)
                                , \_ -> Expect.equal True (List.any (String.contains "claims") claimed.events)
                                ]
                                ()
            , test "a corner-to-corner gap does not enclose" <|
                \_ ->
                    let
                        game =
                            startWithCathedral
                                |> (\g -> placeCovering g Tavern [ ( 0, 1 ) ])
                                |> (\g -> andThenPlace g Tavern [ ( 9, 9 ) ])
                                |> (\g -> andThenPlace g Tavern [ ( 1, 0 ) ])
                    in
                    case game of
                        Nothing ->
                            Expect.fail "sequence should be legal"

                        Just open ->
                            Expect.equal Nothing (Dict.get 0 open.territory)
            , test "captures exactly one enclosed enemy building" <|
                \_ ->
                    let
                        before =
                            startWithCathedral
                                |> (\g -> placeCovering g Stable [ ( 1, 0 ), ( 1, 1 ) ])
                                |> (\g -> andThenPlace g Tavern [ ( 0, 0 ) ])
                                |> (\g -> andThenPlace g Bridge [ ( 7, 0 ), ( 8, 0 ), ( 9, 0 ) ])
                                |> (\g -> andThenPlace g Tavern [ ( 9, 9 ) ])
                    in
                    case before |> Maybe.andThen (\g -> placeOutcome g Tavern [ ( 0, 1 ) ]) of
                        Nothing ->
                            Expect.fail "sequence should be legal"

                        Just ( game, outcome ) ->
                            Expect.all
                                [ \_ -> Expect.equal [ Tavern ] (List.map .kind outcome.captured)
                                , \_ -> Expect.equal False outcome.cathedralCaptured
                                , \_ -> Expect.equal Nothing (Dict.get 0 game.board)
                                , \_ -> Expect.equal (Just Dark) (Dict.get 0 game.territory)
                                , \_ ->
                                    Expect.equal 1
                                        (List.length (List.filter (\kind -> kind == Tavern) game.hands.light))
                                ]
                                ()
            , test "two enemy buildings in a region claim nothing" <|
                \_ ->
                    let
                        before =
                            startWithCathedral
                                |> (\g -> placeCovering g Stable [ ( 0, 1 ), ( 1, 1 ) ])
                                |> (\g -> andThenPlace g Tavern [ ( 0, 0 ) ])
                                |> (\g -> andThenPlace g Tavern [ ( 2, 1 ) ])
                                |> (\g -> andThenPlace g Tavern [ ( 1, 0 ) ])
                                |> (\g -> anyMoveInMaybe g (\( x, y ) -> x >= 7 && y >= 7 && y <= 8))
                                |> (\g -> anyMoveInMaybe g (\( x, y ) -> y == 9 && x >= 7))
                    in
                    case before |> Maybe.andThen (\g -> placeOutcome g Tavern [ ( 2, 0 ) ]) of
                        Nothing ->
                            Expect.fail "sequence should be legal"

                        Just ( game, outcome ) ->
                            Expect.all
                                [ \_ -> Expect.equal [] outcome.captured
                                , \_ -> Expect.equal [] outcome.claimed
                                , \_ -> Expect.equal Nothing (Dict.get 0 game.territory)
                                , \_ -> Expect.equal Nothing (Dict.get 1 game.territory)
                                , \_ -> Expect.equal Nothing (Dict.get 10 game.territory)
                                , \_ -> Expect.equal Nothing (Dict.get 11 game.territory)
                                ]
                                ()
            , test "captures the Cathedral as the sole occupant of a sealed quarter" <|
                \_ ->
                    let
                        before =
                            Game.init
                                |> (\g -> placeCovering g Cathedral [ ( 1, 0 ), ( 0, 1 ), ( 1, 1 ), ( 2, 1 ), ( 1, 2 ), ( 1, 3 ) ])
                                |> (\g -> andThenPlace g Stable [ ( 3, 0 ), ( 3, 1 ) ])
                                |> (\g -> anyMoveInMaybe g (\( x, y ) -> x >= 7 && y >= 8))
                                |> (\g -> andThenPlace g Stable [ ( 3, 2 ), ( 3, 3 ) ])
                                |> (\g -> anyMoveInMaybe g (\( x, y ) -> x >= 6 && y >= 8))
                                |> (\g -> andThenPlace g Bridge [ ( 0, 4 ), ( 1, 4 ), ( 2, 4 ) ])
                                |> (\g -> anyMoveInMaybe g (\( x, y ) -> x >= 6 && y >= 7))
                    in
                    case before |> Maybe.andThen (\g -> placeOutcome g Tavern [ ( 3, 4 ) ]) of
                        Nothing ->
                            Expect.fail "sequence should be legal"

                        Just ( game, outcome ) ->
                            Expect.all
                                [ \_ -> Expect.equal True outcome.cathedralCaptured
                                , \_ -> Expect.equal Captured game.cathedral
                                , \_ ->
                                    Expect.equal False
                                        (List.any (\piece -> piece.kind == Cathedral) (Dict.values game.board))
                                , \_ -> Expect.equal (Just Dark) (Dict.get 0 game.territory)
                                ]
                                ()
            ]
        , describe "scoring and termination"
            [ test "scores only unplaced buildings" <|
                \_ ->
                    let
                        game =
                            startWithCathedral
                                |> (\g -> placeCovering g Manor [ ( 3, 6 ), ( 4, 6 ), ( 5, 6 ), ( 4, 7 ) ])
                                |> (\g -> andThenPlace g Tavern [ ( 9, 9 ) ])
                                |> (\g -> andThenPlace g Tavern [ ( 0, 0 ) ])
                    in
                    case game of
                        Nothing ->
                            Expect.fail "sequence should be legal"

                        Just scored ->
                            Expect.all
                                [ \_ -> Expect.equal { light = 46, dark = 42 } (Game.score scored)
                                , \_ -> Expect.equal Nothing (Game.winner scored)
                                ]
                                ()
            , test "a complete deterministic game ends" <|
                \_ ->
                    let
                        game =
                            playRandom 123456789 500 Game.init
                    in
                    Expect.all
                        [ \_ -> Expect.equal Over game.phase
                        , \_ -> Expect.notEqual Nothing (Game.winner game)
                        ]
                        ()
            ]
        ]


anyMoveInMaybe : Maybe Game -> (Coord -> Bool) -> Maybe Game
anyMoveInMaybe maybeGame predicate =
    maybeGame |> Maybe.andThen (\game -> anyMoveIn game predicate)


playRandom : Int -> Int -> Game -> Game
playRandom seed remaining game =
    if remaining <= 0 || game.phase == Over then
        game

    else
        case Game.legalMoves game of
            [] ->
                game

            moves ->
                let
                    index =
                        modBy (List.length moves) seed
                in
                case List.drop index moves |> List.head of
                    Nothing ->
                        game

                    Just move ->
                        case Game.place move game of
                            Nothing ->
                                game

                            Just ( next, _ ) ->
                                playRandom (nextSeed seed) (remaining - 1) next


nextSeed : Int -> Int
nextSeed seed =
    modBy 2147483647 (seed * 48271)
