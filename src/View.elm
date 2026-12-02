module View exposing (view)

import App exposing (Model, Msg(..))
import Dict exposing (Dict)
import Engine.Coord as Coord exposing (Coord)
import Engine.Game as Game exposing (CathedralState(..), Game, Phase(..), Result(..))
import Engine.Piece as Piece exposing (Kind(..), Side(..))
import Html exposing (Html)
import Html.Attributes as Attr
import Html.Events as Events
import Svg
import Svg.Attributes as SA
import Svg.Events as SE


cell : Int
cell =
    42


origin : Int
origin =
    18


viewSize : Int
viewSize =
    456


at : Int -> Int
at index =
    origin + index * cell


type alias PieceGroup =
    { piece : Piece.PlacedPiece
    , cells : List Coord
    }



-- PAGE


view : Model -> Html Msg
view model =
    Html.div [ Attr.class "page" ]
        [ masthead
        , Html.node "main"
            [ Attr.class "layout" ]
            [ sidePanel model Light
            , boardColumn model
            , sidePanel model Dark
            ]
        , footer
        , rulesOverlay model
        , resultOverlay model
        ]


masthead : Html Msg
masthead =
    Html.node "header"
        [ Attr.class "masthead" ]
        [ Html.div [ Attr.class "crest", Attr.attribute "aria-hidden" "true" ]
            [ Svg.svg [ SA.viewBox "0 0 48 48" ]
                [ Svg.circle [ SA.cx "24", SA.cy "24", SA.r "21" ] []
                , Svg.path [ SA.d "M24 9v30M10 24h28" ] []
                , Svg.path [ SA.class "crest-thin", SA.d "M24 13l7 7-7 7-7-7z" ] []
                ]
            ]
        , Html.div [ Attr.class "titles" ]
            [ Html.h1 [] [ Html.text "Cathedral" ]
            , Html.p [] [ Html.text "The Game of the Mediaeval City" ]
            ]
        ]


boardColumn : Model -> Html Msg
boardColumn model =
    Html.node "section"
        [ Attr.class "board-column" ]
        [ statusPanel model
        , Html.div [ Attr.class "board-host" ] [ boardSvg model ]
        , controls model
        , eventsPanel model
        ]


footer : Html Msg
footer =
    Html.node "footer"
        [ Attr.class "footer" ]
        [ Html.p []
            [ Html.text "An independent implementation of Robert Moore's "
            , Html.em [] [ Html.text "Cathedral" ]
            , Html.text " (1979). Not affiliated with the rights holders."
            ]
        , Html.p [ Attr.class "footer-links" ]
            [ Html.a
                [ Attr.href "https://en.wikipedia.org/wiki/Cathedral_(board_game)"
                , Attr.target "_blank"
                , Attr.rel "noreferrer"
                ]
                [ Html.text "Wikipedia" ]
            , Html.a
                [ Attr.href "http://www.cathedral-game.co.nz/index.html"
                , Attr.target "_blank"
                , Attr.rel "noreferrer"
                ]
                [ Html.text "Official game" ]
            , Html.button
                [ Attr.class "link-button"
                , Attr.type_ "button"
                , Events.onClick OpenRules
                ]
                [ Html.text "Rules" ]
            ]
        ]



-- TRAY


sidePanel : Model -> Side -> Html Msg
sidePanel model side =
    let
        game =
            model.game

        hand =
            case side of
                Light ->
                    game.hands.light

                Dark ->
                    game.hands.dark

        active =
            game.phase == Play && game.turn == side

        groups =
            groupHand hand

        squares =
            List.foldl (\kind total -> total + Piece.area kind) 0 hand

        subtitle =
            case side of
                Light ->
                    "Cathedral " ++ cathedralText game

                Dark ->
                    if game.phase == CathedralPhase then
                        "Waiting to build"

                    else
                        "Builds first"
    in
    Html.node "aside"
        [ Attr.classList
            [ ( "panel", True )
            , ( "tray-panel", True )
            , ( Piece.sideKey (Just side) ++ "-panel", True )
            , ( "active", active )
            ]
        , Attr.attribute "aria-label" (Piece.sideName side ++ " court")
        ]
        [ Html.div [ Attr.class "panel-head" ]
            [ Html.h2 []
                [ Html.span
                    [ Attr.classList
                        [ ( "dot", True )
                        , ( Piece.sideKey (Just side), True )
                        ]
                    ]
                    []
                , Html.text (Piece.sideName side)
                ]
            , Html.p [ Attr.class "panel-sub" ] [ Html.text subtitle ]
            ]
        , cathedralButton model side
        , Html.div [ Attr.class "piece-grid" ]
            (if List.isEmpty groups then
                [ Html.p [ Attr.class "empty-hand" ]
                    [ Html.text "Every building is in the city." ]
                ]

             else
                List.map (pieceButton model side active) groups
            )
        , Html.div [ Attr.class "panel-foot" ]
            [ Html.span []
                [ Html.text
                    (String.fromInt (List.length hand)
                        ++ (if List.length hand == 1 then
                                " piece"

                            else
                                " pieces"
                           )
                    )
                ]
            , Html.span []
                [ Html.text
                    (String.fromInt squares
                        ++ (if squares == 1 then
                                " square "

                            else
                                " squares "
                           )
                        ++ (if game.phase == Over then
                                "unplaced"

                            else
                                "in hand"
                           )
                    )
                ]
            ]
        ]


cathedralText : Game -> String
cathedralText game =
    case game.cathedral of
        InHand ->
            "in hand"

        Placed ->
            "placed"

        Captured ->
            "captured"


cathedralButton : Model -> Side -> Html Msg
cathedralButton model side =
    if side == Light && model.game.phase == CathedralPhase then
        Html.button
            [ Attr.classList
                [ ( "piece-button", True )
                , ( "cathedral-button", True )
                , ( "selected", model.selected == Just Cathedral )
                ]
            , Attr.type_ "button"
            , Attr.attribute "data-kind" "cathedral"
            , Attr.attribute "data-side" "light"
            , Events.onClick SelectCathedral
            , Attr.attribute "aria-pressed"
                (if model.selected == Just Cathedral then
                    "true"

                 else
                    "false"
                )
            ]
            [ Html.span [ Attr.class "mini" ] [ miniSvg Nothing Cathedral ]
            , Html.span [ Attr.class "piece-copy" ]
                [ Html.span [ Attr.class "piece-name" ] [ Html.text "Cathedral" ]
                , Html.span [ Attr.class "piece-size" ] [ Html.text "6" ]
                ]
            , Html.span [ Attr.class "piece-count" ] [ Html.text "neutral" ]
            ]

    else
        Html.text ""


groupHand : List Kind -> List ( Kind, Int )
groupHand hand =
    let
        step kind groups =
            if List.any (\( existing, _ ) -> existing == kind) groups then
                List.map
                    (\( existing, count ) ->
                        if existing == kind then
                            ( existing, count + 1 )

                        else
                            ( existing, count )
                    )
                    groups

            else
                groups ++ [ ( kind, 1 ) ]
    in
    List.foldl step [] hand
        |> List.sortBy (\( kind, _ ) -> ( -(Piece.area kind), Piece.name kind ))


pieceButton : Model -> Side -> Bool -> ( Kind, Int ) -> Html Msg
pieceButton model side active ( kind, count ) =
    let
        selected =
            active && model.selected == Just kind
    in
    Html.button
        [ Attr.classList
            [ ( "piece-button", True )
            , ( "selected", selected )
            ]
        , Attr.type_ "button"
        , Attr.disabled (not active)
        , Attr.attribute "data-kind" (Piece.kindKey kind)
        , Attr.attribute "data-side" (Piece.sideKey (Just side))
        , Attr.title
            (Piece.name kind
                ++ " — "
                ++ String.fromInt (Piece.area kind)
                ++ (if Piece.area kind == 1 then
                        " square"

                    else
                        " squares"
                   )
            )
        , Attr.attribute "aria-pressed"
            (if selected then
                "true"

             else
                "false"
            )
        , Events.onClick (Select kind)
        ]
        [ Html.span [ Attr.class "mini" ] [ miniSvg (Just side) kind ]
        , Html.span [ Attr.class "piece-copy" ]
            [ Html.span [ Attr.class "piece-name" ] [ Html.text (Piece.name kind) ]
            , Html.span [ Attr.class "piece-size" ] [ Html.text (String.fromInt (Piece.area kind)) ]
            ]
        , if count > 1 then
            Html.span [ Attr.class "piece-count" ] [ Html.text ("×" ++ String.fromInt count) ]

          else
            Html.text ""
        ]


miniSvg : Maybe Side -> Kind -> Html Msg
miniSvg side kind =
    case List.head (Piece.orientationsFor side kind) of
        Nothing ->
            Html.text ""

        Just orientation ->
            let
                scale =
                    34 / toFloat (max orientation.width orientation.height)
            in
            Svg.svg
                [ SA.viewBox
                    ("0 0 "
                        ++ String.fromInt orientation.width
                        ++ " "
                        ++ String.fromInt orientation.height
                    )
                , SA.width (String.fromFloat (toFloat orientation.width * scale))
                , SA.height (String.fromFloat (toFloat orientation.height * scale))
                , SA.class "mini-svg"
                , Attr.attribute "aria-hidden" "true"
                ]
                (List.map (miniCell side) orientation.cells)


miniCell : Maybe Side -> Coord -> Svg.Svg Msg
miniCell side ( x, y ) =
    Svg.rect
        [ SA.x (String.fromFloat (toFloat x + 0.06))
        , SA.y (String.fromFloat (toFloat y + 0.06))
        , SA.width "0.88"
        , SA.height "0.88"
        , SA.rx "0.12"
        , SA.class ("mini-cell " ++ pieceSideClass side)
        ]
        []


pieceSideClass : Maybe Side -> String
pieceSideClass side =
    case side of
        Nothing ->
            "cathedral"

        Just value ->
            Piece.sideKey (Just value)



-- STATUS


statusPanel : Model -> Html Msg
statusPanel model =
    let
        game =
            model.game

        over =
            game.phase == Over

        side =
            Game.currentSide game

        scores =
            Game.score game

        prompt =
            statusPrompt model scores

        meta =
            "Cathedral "
                ++ cathedralText game
                ++ (if over then
                        ""

                    else
                        " · move " ++ String.fromInt game.moveCount
                   )
    in
    Html.div
        [ Attr.classList
            [ ( "status", True )
            , ( "panel", True )
            , ( "is-over", over )
            ]
        ]
        [ Html.div [ Attr.class "status-row" ]
            [ Html.span
                [ Attr.classList
                    [ ( "turn-chip", True )
                    , ( Piece.sideKey (Just side), True )
                    , ( "over", over )
                    ]
                ]
                [ Html.span [ Attr.class "dot" ] []
                , Html.text
                    (if over then
                        "Game over"

                     else
                        Piece.sideName side ++ " to move"
                    )
                ]
            , Html.span [ Attr.class "status-meta" ] [ Html.text meta ]
            ]
        , Html.p [ Attr.class "prompt" ] [ Html.text prompt ]
        , Html.p [ Attr.class "notice" ]
            [ Html.text (Maybe.withDefault "" model.notice) ]
        ]


statusPrompt : Model -> { light : Int, dark : Int } -> String
statusPrompt model scores =
    case Game.winner model.game of
        Just Draw ->
            "The city is divided. Both factions leave "
                ++ String.fromInt scores.light
                ++ " unplaced squares."

        Just (Win side) ->
            Piece.sideName side
                ++ " prevails. Unplaced squares — Light "
                ++ String.fromInt scores.light
                ++ ", Dark "
                ++ String.fromInt scores.dark
                ++ "."

        Nothing ->
            if model.game.phase == CathedralPhase then
                "Place the Cathedral anywhere in the city. Rotate with R, then click a cell."

            else
                case model.selected of
                    Just kind ->
                        Piece.name kind ++ " selected — rotate with R, then click the board."

                    Nothing ->
                        "Choose a building from your court."



-- CONTROLS


controls : Model -> Html Msg
controls model =
    let
        over =
            model.game.phase == Over

        side =
            Game.currentSide model.game

        rotationCount =
            case model.selected of
                Nothing ->
                    0

                Just kind ->
                    List.length
                        (Piece.orientationsFor
                            (if kind == Cathedral then
                                Nothing

                             else
                                Just side
                            )
                            kind
                        )
    in
    Html.div [ Attr.class "controls" ]
        [ Html.div [ Attr.class "control-row" ]
            [ button "rotate" "Rotate" [ kbd "R" ] (model.selected /= Nothing && not over) Rotate
            , button "undo" "Undo" [ kbd "U" ] (not (List.isEmpty model.history)) Undo
            , button "new" "New game" [] True NewGame
            , button "ghost" "Rules" [] True OpenRules
            ]
        , Html.div [ Attr.class "selection-line" ]
            (case model.selected of
                Just kind ->
                    [ Html.span
                        [ Attr.classList
                            [ ( "swatch", True )
                            , ( Piece.sideKey (Just side), True )
                            ]
                        ]
                        []
                    , Html.text
                        (Piece.name kind
                            ++ (if rotationCount > 1 then
                                    " · facing "
                                        ++ String.fromInt (model.rotation + 1)
                                        ++ " of "
                                        ++ String.fromInt rotationCount

                                else
                                    ""
                               )
                        )
                    ]

                Nothing ->
                    [ Html.span [ Attr.class "selection-hint" ]
                        [ Html.text "No building selected" ]
                    ]
            )
        ]


button : String -> String -> List (Html Msg) -> Bool -> Msg -> Html Msg
button extraClass label extra enabled msg =
    Html.button
        [ Attr.classList
            [ ( "button", True )
            , ( extraClass, True )
            ]
        , Attr.type_ "button"
        , Attr.disabled (not enabled)
        , Events.onClick msg
        ]
        (Html.text label :: extra)


kbd : String -> Html Msg
kbd label =
    Html.node "kbd" [] [ Html.text label ]


eventsPanel : Model -> Html Msg
eventsPanel model =
    let
        recent =
            List.take 3 model.game.events
    in
    Html.div [ Attr.class "events panel" ]
        [ Html.h2 [] [ Html.text "Chronicle" ]
        , if List.isEmpty recent then
            Html.p [ Attr.class "muted" ] [ Html.text "The city waits." ]

          else
            Html.ol [] (List.indexedMap eventItem recent)
        ]


eventItem : Int -> String -> Html Msg
eventItem index event =
    Html.li
        [ Attr.classList [ ( "latest", index == 0 ) ] ]
        [ Html.text event ]



-- BOARD


boardSvg : Model -> Html Msg
boardSvg model =
    Svg.svg
        [ SA.viewBox ("0 0 " ++ String.fromInt viewSize ++ " " ++ String.fromInt viewSize)
        , SA.class "board"
        , Attr.attribute "role" "img"
        , Attr.attribute "aria-label" "The city board"
        , SE.onMouseOut ClearHover
        ]
        ([ defs
         , Svg.rect
            [ SA.class "wall"
            , SA.x "2"
            , SA.y "2"
            , SA.width (String.fromInt (viewSize - 4))
            , SA.height (String.fromInt (viewSize - 4))
            , SA.rx "12"
            ]
            []
         , Svg.rect
            [ SA.class "board-surface"
            , SA.x (String.fromInt origin)
            , SA.y (String.fromInt origin)
            , SA.width (String.fromInt (cell * 10))
            , SA.height (String.fromInt (cell * 10))
            ]
            []
         ]
            ++ merlons
            ++ [ Svg.g [] (territoryRects model.game)
               , gridLines
               , Svg.g [] (List.map (pieceGroup model.game) (groupPieces model.game.board))
               , Svg.g [ SA.class "preview" ] (previewGlyphs model)
               , Svg.g [] (hitCells model.selected)
               ]
        )


defs : Svg.Svg Msg
defs =
    Svg.defs []
        [ gradient "grad-light" [ ( "0%", "#f4e9c8" ), ( "100%", "#d8c48a" ) ]
        , gradient "grad-dark" [ ( "0%", "#6c3b25" ), ( "100%", "#452113" ) ]
        , gradient "grad-cathedral" [ ( "0%", "#d5d2c8" ), ( "100%", "#a7a399" ) ]
        , territoryPattern "territory-light" "rgba(186,144,64,0.10)" "rgba(176,134,56,0.34)"
        , territoryPattern "territory-dark" "rgba(94,54,34,0.10)" "rgba(80,44,28,0.36)"
        ]


gradient : String -> List ( String, String ) -> Svg.Svg Msg
gradient identifier stops =
    Svg.linearGradient
        [ SA.id identifier
        , SA.x1 "0"
        , SA.y1 "0"
        , SA.x2 "0.45"
        , SA.y2 "1"
        ]
        (List.map
            (\( offset, color ) ->
                Svg.stop [ SA.offset offset, SA.stopColor color ] []
            )
            stops
        )


territoryPattern : String -> String -> String -> Svg.Svg Msg
territoryPattern identifier background lineColor =
    Svg.pattern
        [ SA.id identifier
        , SA.width "9"
        , SA.height "9"
        , SA.patternUnits "userSpaceOnUse"
        , SA.patternTransform "rotate(45)"
        ]
        [ Svg.rect
            [ SA.width "9"
            , SA.height "9"
            , SA.fill background
            ]
            []
        , Svg.line
            [ SA.x1 "0"
            , SA.y1 "0"
            , SA.x2 "0"
            , SA.y2 "9"
            , SA.stroke lineColor
            , SA.strokeWidth "2.4"
            ]
            []
        ]


merlons : List (Svg.Svg Msg)
merlons =
    let
        sideMerlons =
            List.range 0 9
                |> List.concatMap
                    (\index ->
                        let
                            offset =
                                String.fromInt (origin + index * cell + 7)
                        in
                        [ merlon offset "2" "28" "11"
                        , merlon offset (String.fromInt (viewSize - 13)) "28" "11"
                        , merlon "2" offset "11" "28"
                        , merlon (String.fromInt (viewSize - 13)) offset "11" "28"
                        ]
                    )
    in
    sideMerlons
        ++ [ tower "2" "2"
           , tower (String.fromInt (viewSize - 15)) "2"
           , tower "2" (String.fromInt (viewSize - 15))
           , tower (String.fromInt (viewSize - 15)) (String.fromInt (viewSize - 15))
           ]


merlon : String -> String -> String -> String -> Svg.Svg Msg
merlon x y width height =
    Svg.rect
        [ SA.class "merlon"
        , SA.x x
        , SA.y y
        , SA.width width
        , SA.height height
        , SA.rx "2"
        ]
        []


tower : String -> String -> Svg.Svg Msg
tower x y =
    Svg.rect
        [ SA.class "tower"
        , SA.x x
        , SA.y y
        , SA.width "13"
        , SA.height "13"
        , SA.rx "2"
        ]
        []


gridLines : Svg.Svg Msg
gridLines =
    let
        vertical =
            List.range 1 9
                |> List.map
                    (\index ->
                        "M"
                            ++ String.fromInt (at index)
                            ++ " "
                            ++ String.fromInt origin
                            ++ "V"
                            ++ String.fromInt (origin + cell * 10)
                    )

        horizontal =
            List.range 1 9
                |> List.map
                    (\index ->
                        "M"
                            ++ String.fromInt origin
                            ++ " "
                            ++ String.fromInt (at index)
                            ++ "H"
                            ++ String.fromInt (origin + cell * 10)
                    )
    in
    Svg.path
        [ SA.class "grid-lines"
        , SA.d (String.concat (vertical ++ horizontal))
        ]
        []


territoryRects : Game -> List (Svg.Svg Msg)
territoryRects game =
    Dict.foldl
        (\index side rects ->
            let
                ( x, y ) =
                    Coord.coordFromIndex index
            in
            Svg.rect
                [ SA.class "territory"
                , SA.x (String.fromInt (at x))
                , SA.y (String.fromInt (at y))
                , SA.width (String.fromInt cell)
                , SA.height (String.fromInt cell)
                , SA.fill ("url(#territory-" ++ Piece.sideKey (Just side) ++ ")")
                ]
                []
                :: rects
        )
        []
        game.territory


groupPieces : Dict Int Piece.PlacedPiece -> List PieceGroup
groupPieces board =
    Dict.foldl
        (\index piece groups ->
            Dict.update piece.id
                (\existing ->
                    case existing of
                        Nothing ->
                            Just { piece = piece, cells = [ Coord.coordFromIndex index ] }

                        Just group ->
                            Just { group | cells = Coord.coordFromIndex index :: group.cells }
                )
                groups
        )
        Dict.empty
        board
        |> Dict.values


pieceGroup : Game -> PieceGroup -> Svg.Svg Msg
pieceGroup game group =
    let
        piece =
            group.piece

        sideClass =
            pieceSideClass piece.side

        last =
            case game.lastPlaced of
                Just identifier ->
                    piece.id == identifier

                Nothing ->
                    False

        mark =
            if piece.kind == Cathedral then
                cathedralMark group.cells

            else
                []
    in
    Svg.g
        [ SA.class
            ("piece "
                ++ sideClass
                ++ (if last then
                        " last"

                    else
                        ""
                   )
            )
        ]
        (Svg.title [] [ Svg.text (Piece.name piece.kind) ]
            :: List.map cellRect group.cells
            ++ mark
        )


cellRect : Coord -> Svg.Svg Msg
cellRect ( x, y ) =
    Svg.rect
        [ SA.class "cell"
        , SA.x (String.fromInt (at x + 1))
        , SA.y (String.fromInt (at y + 1))
        , SA.width (String.fromInt (cell - 2))
        , SA.height (String.fromInt (cell - 2))
        , SA.rx "4"
        ]
        []


cathedralMark : List Coord -> List (Svg.Svg Msg)
cathedralMark cells =
    case List.head cells of
        Nothing ->
            []

        Just first ->
            let
                ( best, _ ) =
                    List.foldl
                        (\candidate (( bestCell, bestCount ) as acc) ->
                            let
                                count =
                                    List.length (List.filter (\other -> distance candidate other == 1) cells)
                            in
                            if count > bestCount then
                                ( candidate, count )

                            else
                                acc
                        )
                        ( first, -1 )
                        cells

                ( x, y ) =
                    best

                cx =
                    toFloat (at x) + toFloat cell / 2

                cy =
                    toFloat (at y) + toFloat cell / 2
            in
            [ Svg.g
                [ SA.class "cathedral-mark"
                , SA.transform
                    ("translate("
                        ++ String.fromFloat cx
                        ++ " "
                        ++ String.fromFloat cy
                        ++ ")"
                    )
                ]
                [ Svg.circle [ SA.r "8.5" ] []
                , Svg.path [ SA.d "M0 -6.5V6.5M-6.5 0H6.5" ] []
                ]
            ]


distance : Coord -> Coord -> Int
distance ( x1, y1 ) ( x2, y2 ) =
    abs (x1 - x2) + abs (y1 - y2)


previewGlyphs : Model -> List (Svg.Svg Msg)
previewGlyphs model =
    case ( model.selected, model.hover ) of
        ( Just kind, Just ( hoverX, hoverY ) ) ->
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
                    []

                Just orientation ->
                    let
                        move =
                            { move0
                                | x = hoverX - (orientation.width // 2)
                                , y = hoverY - (orientation.height // 2)
                            }

                        legal =
                            Game.canPlace model.game move

                        cells =
                            Piece.moveCells orientationSide move
                                |> List.filter Coord.inBounds
                    in
                    List.map
                        (\( x, y ) ->
                            Svg.rect
                                [ SA.class
                                    ("ghost"
                                        ++ (if legal then
                                                ""

                                            else
                                                " illegal"
                                           )
                                    )
                                , SA.x (String.fromInt (at x + 1))
                                , SA.y (String.fromInt (at y + 1))
                                , SA.width (String.fromInt (cell - 3))
                                , SA.height (String.fromInt (cell - 3))
                                , SA.rx "4"
                                ]
                                []
                        )
                        cells

        _ ->
            []


hitCells : Maybe Kind -> List (Svg.Svg Msg)
hitCells selected =
    List.concatMap
        (\y ->
            List.map
                (\x ->
                    Svg.rect
                        [ SA.class
                            ("hit"
                                ++ (if selected == Nothing then
                                        " idle"

                                    else
                                        ""
                                   )
                            )
                        , SA.x (String.fromInt (at x))
                        , SA.y (String.fromInt (at y))
                        , SA.width (String.fromInt cell)
                        , SA.height (String.fromInt cell)
                        , SA.fill "transparent"
                        , SE.onClick (ClickedCell x y)
                        , SE.onMouseOver (HoverCell x y)
                        ]
                        []
                )
                (List.range 0 9)
        )
        (List.range 0 9)



-- OVERLAYS


rulesOverlay : Model -> Html Msg
rulesOverlay model =
    if not model.showRules then
        Html.text ""

    else
        Html.div [ Attr.class "modal-backdrop" ]
            [ Html.div
                [ Attr.class "modal"
                , Attr.attribute "role" "dialog"
                , Attr.attribute "aria-modal" "true"
                , Attr.attribute "aria-labelledby" "rules-title"
                ]
                [ Html.div [ Attr.class "modal-head" ]
                    [ Html.h2 [ Attr.id "rules-title" ] [ Html.text "How to Play" ]
                    , Html.button
                        [ Attr.class "icon-button"
                        , Attr.type_ "button"
                        , Attr.attribute "aria-label" "Close rules"
                        , Events.onClick CloseRules
                        ]
                        [ Html.text "×" ]
                    ]
                , Html.div [ Attr.class "modal-body rules-body" ]
                    [ ruleSection "The city" "Ten by ten squares, enclosed by a wall. Light and dark factions each hold fourteen buildings; the Cathedral is neutral."
                    , ruleSection "The opening" "Light places the Cathedral anywhere in the city. Dark then places the first building, and play alternates."
                    , ruleSection "Your turn" "Place one of your buildings on empty squares inside the wall. It may face any way and may touch anything. You may build on your own territory, never on your opponent's."
                    , ruleSection "Claiming the city" "If your buildings and the city wall completely enclose an area, wall to wall, that area becomes your territory. A corner-to-corner gap is not a wall. The Cathedral never forms part of a boundary. Neither player may claim space on their first building move."
                    , ruleSection "Captures" "If the enclosed area holds exactly one enemy building, or the Cathedral, it is captured immediately: a building returns to its owner's court; the Cathedral is gone for good. Two or more pieces in the area are safe, and nothing there is claimed."
                    , ruleSection "The end" "The game ends when neither player can move. The player with the fewest unplaced squares wins; equal totals are a draw. A player who cannot move passes, and the other continues."
                    , Html.section [ Attr.class "rules-controls" ]
                        [ Html.h3 [] [ Html.text "Controls" ]
                        , Html.p [] [ Html.text "Click a building to select it. R rotates, U undoes, Escape deselects. Click the board to place the ghosted piece." ]
                        ]
                    ]
                , Html.div [ Attr.class "modal-actions" ]
                    [ Html.button
                        [ Attr.class "button primary"
                        , Attr.type_ "button"
                        , Events.onClick CloseRules
                        ]
                        [ Html.text "Close" ]
                    ]
                ]
            ]


ruleSection : String -> String -> Html Msg
ruleSection heading body =
    Html.section []
        [ Html.h3 [] [ Html.text heading ]
        , Html.p [] [ Html.text body ]
        ]


resultOverlay : Model -> Html Msg
resultOverlay model =
    let
        game =
            model.game
    in
    if game.phase /= Over || model.resultDismissed then
        Html.text ""

    else
        case Game.winner game of
            Nothing ->
                Html.text ""

            Just result ->
                let
                    scores =
                        Game.score game

                    heading =
                        case result of
                            Draw ->
                                "A divided city"

                            Win side ->
                                Piece.sideName side ++ " prevails"

                    detail =
                        case result of
                            Draw ->
                                "Both factions leave "
                                    ++ String.fromInt scores.light
                                    ++ " squares unplaced."

                            Win side ->
                                Piece.sideName side
                                    ++ " leaves "
                                    ++ String.fromInt
                                        (case side of
                                            Light ->
                                                scores.light

                                            Dark ->
                                                scores.dark
                                        )
                                    ++ " squares unplaced; "
                                    ++ Piece.sideName
                                        (case side of
                                            Light ->
                                                Dark

                                            Dark ->
                                                Light
                                        )
                                    ++ " leaves "
                                    ++ String.fromInt
                                        (case side of
                                            Light ->
                                                scores.dark

                                            Dark ->
                                                scores.light
                                        )
                                    ++ "."
                in
                Html.div [ Attr.class "modal-backdrop" ]
                    [ Html.div
                        [ Attr.classList
                            [ ( "modal", True )
                            , ( "result-modal", True )
                            ]
                        , Attr.attribute "role" "dialog"
                        , Attr.attribute "aria-modal" "true"
                        , Attr.attribute "aria-labelledby" "result-title"
                        ]
                        [ Html.div [ Attr.class "modal-head" ]
                            [ Html.h2 [ Attr.id "result-title" ] [ Html.text heading ]
                            , Html.button
                                [ Attr.class "icon-button"
                                , Attr.type_ "button"
                                , Attr.attribute "aria-label" "Close result"
                                , Events.onClick DismissResult
                                ]
                                [ Html.text "×" ]
                            ]
                        , Html.div [ Attr.class "modal-body" ]
                            [ Html.p [ Attr.class "result-detail" ] [ Html.text detail ]
                            , Html.p [ Attr.class "muted" ] [ Html.text "Fewer unplaced squares wins. A player who cannot move passes." ]
                            ]
                        , Html.div [ Attr.class "modal-actions" ]
                            [ Html.button
                                [ Attr.class "button primary"
                                , Attr.type_ "button"
                                , Events.onClick NewGame
                                ]
                                [ Html.text "Play again" ]
                            , Html.button
                                [ Attr.class "button"
                                , Attr.type_ "button"
                                , Attr.disabled (List.isEmpty model.history)
                                , Events.onClick Undo
                                ]
                                [ Html.text "Undo last move" ]
                            , Html.button
                                [ Attr.class "button"
                                , Attr.type_ "button"
                                , Events.onClick DismissResult
                                ]
                                [ Html.text "Review the board" ]
                            ]
                        ]
                    ]
