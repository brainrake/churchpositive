module Engine.Piece exposing
    ( Kind(..)
    , Move
    , Orientation
    , PlacedPiece
    , Side(..)
    , allKinds
    , area
    , inventory
    , kindKey
    , moveCells
    , name
    , orientationAt
    , orientationsFor
    , sideKey
    , sideName
    )

import Dict exposing (Dict)
import Engine.Coord as Coord exposing (Coord)
import Set


type Side
    = Light
    | Dark


type Kind
    = Cathedral
    | Tavern
    | Stable
    | Inn
    | Bridge
    | Square
    | Abbey
    | Manor
    | Infirmary
    | Castle
    | Tower
    | Academy


type alias PlacedPiece =
    { id : Int
    , kind : Kind
    , side : Maybe Side
    }


type alias Orientation =
    { cells : List Coord
    , width : Int
    , height : Int
    }


type alias Move =
    { kind : Kind
    , rotation : Int
    , x : Int
    , y : Int
    }


inventory : List Kind
inventory =
    [ Manor
    , Abbey
    , Infirmary
    , Castle
    , Tower
    , Academy
    , Square
    , Bridge
    , Inn
    , Inn
    , Stable
    , Stable
    , Tavern
    , Tavern
    ]


allKinds : List Kind
allKinds =
    Cathedral :: inventory


name : Kind -> String
name kind =
    case kind of
        Cathedral ->
            "Cathedral"

        Tavern ->
            "Tavern"

        Stable ->
            "Stable"

        Inn ->
            "Inn"

        Bridge ->
            "Bridge"

        Square ->
            "Square"

        Abbey ->
            "Abbey"

        Manor ->
            "Manor"

        Infirmary ->
            "Infirmary"

        Castle ->
            "Castle"

        Tower ->
            "Tower"

        Academy ->
            "Academy"


sideName : Side -> String
sideName side =
    case side of
        Light ->
            "Light"

        Dark ->
            "Dark"


sideKey : Maybe Side -> String
sideKey side =
    case side of
        Nothing ->
            "neutral"

        Just Light ->
            "light"

        Just Dark ->
            "dark"


kindKey : Kind -> String
kindKey kind =
    case kind of
        Cathedral ->
            "cathedral"

        Tavern ->
            "tavern"

        Stable ->
            "stable"

        Inn ->
            "inn"

        Bridge ->
            "bridge"

        Square ->
            "square"

        Abbey ->
            "abbey"

        Manor ->
            "manor"

        Infirmary ->
            "infirmary"

        Castle ->
            "castle"

        Tower ->
            "tower"

        Academy ->
            "academy"


area : Kind -> Int
area kind =
    List.length (shapeFor Nothing kind)


shapeFor : Maybe Side -> Kind -> List Coord
shapeFor side kind =
    case ( side, kind ) of
        ( Just Dark, Abbey ) ->
            [ ( 2, 0 ), ( 1, 0 ), ( 1, 1 ), ( 0, 1 ) ]

        ( Just Dark, Academy ) ->
            [ ( 1, 0 ), ( 1, 1 ), ( 0, 1 ), ( 2, 2 ), ( 1, 2 ) ]

        _ ->
            case kind of
                Cathedral ->
                    [ ( 1, 0 ), ( 0, 1 ), ( 1, 1 ), ( 2, 1 ), ( 1, 2 ), ( 1, 3 ) ]

                Tavern ->
                    [ ( 0, 0 ) ]

                Stable ->
                    [ ( 0, 0 ), ( 1, 0 ) ]

                Inn ->
                    [ ( 0, 0 ), ( 1, 0 ), ( 1, 1 ) ]

                Bridge ->
                    [ ( 0, 0 ), ( 1, 0 ), ( 2, 0 ) ]

                Square ->
                    [ ( 0, 0 ), ( 1, 0 ), ( 0, 1 ), ( 1, 1 ) ]

                Abbey ->
                    [ ( 0, 0 ), ( 1, 0 ), ( 1, 1 ), ( 2, 1 ) ]

                Manor ->
                    [ ( 0, 0 ), ( 1, 0 ), ( 2, 0 ), ( 1, 1 ) ]

                Infirmary ->
                    [ ( 1, 0 ), ( 0, 1 ), ( 1, 1 ), ( 2, 1 ), ( 1, 2 ) ]

                Castle ->
                    [ ( 0, 0 ), ( 1, 0 ), ( 0, 1 ), ( 0, 2 ), ( 1, 2 ) ]

                Tower ->
                    [ ( 2, 0 ), ( 1, 1 ), ( 2, 1 ), ( 0, 2 ), ( 1, 2 ) ]

                Academy ->
                    [ ( 1, 0 ), ( 1, 1 ), ( 2, 1 ), ( 0, 2 ), ( 1, 2 ) ]


normalize : List Coord -> List Coord
normalize cells =
    let
        minX =
            List.minimum (List.map Tuple.first cells) |> Maybe.withDefault 0

        minY =
            List.minimum (List.map Tuple.second cells) |> Maybe.withDefault 0
    in
    cells
        |> List.map (\( x, y ) -> ( x - minX, y - minY ))
        |> List.sortBy (\( x, y ) -> ( y, x ))


rotate90 : List Coord -> List Coord
rotate90 cells =
    cells
        |> List.map (\( x, y ) -> ( -y, x ))
        |> normalize


cellsKey : List Coord -> String
cellsKey cells =
    cells
        |> List.map (\( x, y ) -> String.fromInt x ++ "," ++ String.fromInt y)
        |> String.join ";"


makeOrientation : List Coord -> Orientation
makeOrientation cells =
    { cells = cells
    , width = (List.maximum (List.map Tuple.first cells) |> Maybe.withDefault 0) + 1
    , height = (List.maximum (List.map Tuple.second cells) |> Maybe.withDefault 0) + 1
    }


distinctOrientations : List Coord -> List Orientation
distinctOrientations cells =
    let
        go remaining current seen acc =
            if remaining == 0 then
                List.reverse acc

            else
                let
                    key =
                        cellsKey current
                in
                if Set.member key seen then
                    go (remaining - 1) (rotate90 current) seen acc

                else
                    go (remaining - 1)
                        (rotate90 current)
                        (Set.insert key seen)
                        (makeOrientation current :: acc)
    in
    go 4 (normalize cells) Set.empty []


orientationTable : Dict String (List Orientation)
orientationTable =
    let
        entry side kind =
            ( sideKey side ++ ":" ++ kindKey kind
            , distinctOrientations (shapeFor side kind)
            )
    in
    Dict.fromList
        (entry Nothing Cathedral
            :: List.map (entry (Just Light)) inventory
            ++ List.map (entry (Just Dark)) inventory
        )


orientationsFor : Maybe Side -> Kind -> List Orientation
orientationsFor side kind =
    Dict.get (sideKey side ++ ":" ++ kindKey kind) orientationTable
        |> Maybe.withDefault []


orientationAt : Maybe Side -> Move -> Maybe Orientation
orientationAt side move =
    if move.kind == Cathedral then
        orientationsFor Nothing Cathedral
            |> List.drop move.rotation
            |> List.head

    else
        orientationsFor side move.kind
            |> List.drop move.rotation
            |> List.head


moveCells : Maybe Side -> Move -> List Coord
moveCells side move =
    case orientationAt side move of
        Nothing ->
            []

        Just orientation ->
            List.map
                (\( x, y ) -> ( move.x + x, move.y + y ))
                orientation.cells
