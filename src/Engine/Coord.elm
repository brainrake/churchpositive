module Engine.Coord exposing
    ( Coord
    , add
    , boardSize
    , cellIndex
    , coordFromIndex
    , inBounds
    , neighbours4
    , neighbours8
    )


type alias Coord =
    ( Int, Int )


boardSize : Int
boardSize =
    10


cellIndex : Coord -> Int
cellIndex ( x, y ) =
    y * boardSize + x


coordFromIndex : Int -> Coord
coordFromIndex index =
    ( modBy boardSize index, index // boardSize )


inBounds : Coord -> Bool
inBounds ( x, y ) =
    x >= 0 && x < boardSize && y >= 0 && y < boardSize


add : Coord -> Coord -> Coord
add ( x1, y1 ) ( x2, y2 ) =
    ( x1 + x2, y1 + y2 )


neighbours4 : Coord -> List Coord
neighbours4 ( x, y ) =
    [ ( x + 1, y )
    , ( x - 1, y )
    , ( x, y + 1 )
    , ( x, y - 1 )
    ]
        |> List.filter inBounds


neighbours8 : Coord -> List Coord
neighbours8 ( x, y ) =
    [ ( x - 1, y - 1 )
    , ( x, y - 1 )
    , ( x + 1, y - 1 )
    , ( x - 1, y )
    , ( x + 1, y )
    , ( x - 1, y + 1 )
    , ( x, y + 1 )
    , ( x + 1, y + 1 )
    ]
        |> List.filter inBounds
