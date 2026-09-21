module BoardSize exposing (BoardSize(..), all, fromInt, next, toInt)


type BoardSize
    = Nine
    | Thirteen
    | Nineteen


all : List BoardSize
all =
    [ Nine, Thirteen, Nineteen ]


toInt : BoardSize -> Int
toInt boardSize =
    case boardSize of
        Nine ->
            9

        Thirteen ->
            13

        Nineteen ->
            19


fromInt : Int -> Maybe BoardSize
fromInt size =
    case size of
        9 ->
            Just Nine

        13 ->
            Just Thirteen

        19 ->
            Just Nineteen

        _ ->
            Nothing


next : BoardSize -> BoardSize
next boardSize =
    case boardSize of
        Nine ->
            Thirteen

        Thirteen ->
            Nineteen

        Nineteen ->
            Nine
