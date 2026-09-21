module Game exposing
    ( Game
    , HandicapStyle(..)
    , Sgf
    , fresh
    , fromSgf
    , gameInfoParser
    , handicapCount
    , handicapPositions
    , handicapStyle
    , info
    , infoToSgf
    , isStarted
    , makeMove
    , moveHandicapStone
    , nextHandicapCount
    , setBoardSize
    , setHandicapCount
    , standardHandicapPositions
    , startCustomHandicap
    , toBoard
    , toSgf
    , toString
    , toTurn
    , undoMove
    )

import Board exposing (Board)
import BoardSize exposing (BoardSize)
import List.Extra as ListExtra
import Move exposing (Move)
import Parser exposing ((|.), (|=), Parser)
import Player exposing (Player)
import Position exposing (Position)
import Time


type HandicapStyle
    = Fixed
    | Custom


type alias Handicap =
    { positions : List Position
    , style : HandicapStyle
    }


type alias Game =
    { infos : GameInfos
    , moves : List Move
    , moveInfos : List GameInfos
    , boardSize : BoardSize
    , handicap : Handicap
    , firstPlayer : Player
    }


type Sgf
    = Sgf String


type alias GameInfo =
    { attribute : String
    , values : List String
    }


type alias GameInfos =
    List GameInfo


fresh : BoardSize -> Game
fresh boardSize =
    { infos =
        [ info "GM" "1"
        , info "FF" "4"
        , info "CA" "UTF-8"
        , info "KM" "0"
        , info "DT" "_the time_"
        , info "PB" "_player black_"
        , info "BR" "_black rank_"
        , info "PW" "_player white_"
        , info "WR" "_white rank_"
        , info "GN" "_Game Name_"
        , info "GC" "_Game Comment_"
        , info "AP" "GOBAN 1.2"
        ]
    , moves = []
    , moveInfos = []
    , boardSize = boardSize
    , handicap = { positions = [], style = Fixed }
    , firstPlayer = Player.black
    }


info : String -> String -> GameInfo
info attribute value =
    { attribute = attribute, values = [ value ] }


infoWithValues : String -> List String -> GameInfo
infoWithValues attribute values =
    { attribute = attribute, values = values }


infoToSgf : GameInfo -> String
infoToSgf gameInfo =
    gameInfo.attribute
        ++ String.concat (List.map (\value -> "[" ++ escapeSgfValue value ++ "]") gameInfo.values)


escapeSgfValue : String -> String
escapeSgfValue value =
    value
        |> String.replace "\\" "\\\\"
        |> String.replace "]" "\\]"


managedAttributes : List String
managedAttributes =
    [ "SZ", "HA", "AB", "PL" ]


allInfos : Game -> GameInfos
allInfos game =
    let
        baseInfos =
            List.filter (\gameInfo -> not (List.member gameInfo.attribute managedAttributes)) game.infos

        sizeInfo =
            info "SZ" (String.fromInt (BoardSize.toInt game.boardSize))

        setupInfos =
            case game.handicap.positions of
                [] ->
                    if game.firstPlayer == Player.white then
                        [ info "PL" "W" ]

                    else
                        []

                positions ->
                    [ info "HA" (String.fromInt (List.length positions))
                    , infoWithValues "AB" (List.map Position.toSgf positions)
                    , info "PL" (Player.toSgf game.firstPlayer)
                    ]
    in
    baseInfos ++ [ sizeInfo ] ++ setupInfos


toSgf : Game -> Sgf
toSgf game =
    let
        attributes =
            String.concat (List.map infoToSgf (allInfos game))

        moveList =
            game.moves
                |> List.indexedMap
                    (\index move ->
                        Move.toSgf move
                            ++ (game.moveInfos
                                    |> ListExtra.getAt index
                                    |> Maybe.withDefault []
                                    |> List.map infoToSgf
                                    |> String.concat
                               )
                    )
                |> String.join ";"

        madeMoves =
            if String.isEmpty moveList then
                ""

            else
                ";" ++ moveList
    in
    Sgf ("(;" ++ attributes ++ madeMoves ++ ")")


toString : Sgf -> String
toString (Sgf sgf) =
    sgf


readValues : GameInfos -> String -> List String
readValues infos attribute =
    infos
        |> List.filter (\gameInfo -> gameInfo.attribute == attribute)
        |> List.concatMap .values


readValue : GameInfos -> String -> Maybe String
readValue infos attribute =
    List.head (readValues infos attribute)


parseBoardSize : GameInfos -> BoardSize
parseBoardSize infos =
    readValue infos "SZ"
        |> Maybe.andThen String.toInt
        |> Maybe.andThen BoardSize.fromInt
        |> Maybe.withDefault BoardSize.Nineteen


parsePosition : String -> Maybe Position
parsePosition value =
    case Parser.run Position.fromSgf value of
        Ok position ->
            Just position

        Err _ ->
            Nothing


isPositionOnSize : BoardSize -> Position -> Bool
isPositionOnSize boardSize =
    Position.isWithinSquare (BoardSize.toInt boardSize)


handicapFromInfos : BoardSize -> GameInfos -> Handicap
handicapFromInfos boardSize infos =
    let
        declaredCount =
            readValue infos "HA"
                |> Maybe.andThen String.toInt
                |> Maybe.withDefault 0

        parsedPositions =
            readValues infos "AB"
                |> List.filterMap parsePosition
                |> List.filter (isPositionOnSize boardSize)

        positions =
            if List.isEmpty parsedPositions then
                standardHandicapPositions boardSize declaredCount

            else
                parsedPositions

        style =
            if positions == standardHandicapPositions boardSize (List.length positions) then
                Fixed

            else
                Custom
    in
    { positions = positions, style = style }


firstPlayerFromInfos : GameInfos -> Handicap -> Player
firstPlayerFromInfos infos handicap =
    case readValue infos "PL" of
        Just "B" ->
            Player.black

        Just "W" ->
            Player.white

        _ ->
            if List.isEmpty handicap.positions then
                Player.black

            else
                Player.white


fromParsing : GameInfos -> List ( Move, GameInfos ) -> Game
fromParsing infos parsedMoves =
    let
        boardSize =
            parseBoardSize infos

        handicap =
            handicapFromInfos boardSize infos
    in
    { infos = List.filter (\gameInfo -> not (List.member gameInfo.attribute managedAttributes)) infos
    , moves = List.map Tuple.first parsedMoves
    , moveInfos = List.map Tuple.second parsedMoves
    , boardSize = boardSize
    , handicap = handicap
    , firstPlayer = firstPlayerFromInfos infos handicap
    }


type alias SgfNode =
    GameInfos


type SgfTree
    = SgfTree
        { sequence : List SgfNode
        , variations : List SgfTree
        }


fromSgf : Parser Game
fromSgf =
    Parser.succeed gameFromTree
        |. sgfSpaces
        |= gameTreeParser
        |. sgfSpaces
        |. Parser.end


gameFromTree : SgfTree -> Game
gameFromTree tree =
    case mainLine tree of
        rootNode :: moveNodes ->
            let
                boardSize =
                    parseBoardSize rootNode
            in
            fromParsing rootNode (List.filterMap (moveFromNode boardSize) moveNodes)

        [] ->
            fresh BoardSize.Nineteen


mainLine : SgfTree -> List SgfNode
mainLine (SgfTree tree) =
    tree.sequence
        ++ (case List.head tree.variations of
                Just variation ->
                    mainLine variation

                Nothing ->
                    []
           )


moveFromNode : BoardSize -> SgfNode -> Maybe ( Move, GameInfos )
moveFromNode boardSize node =
    let
        moveFor player value =
            let
                maybePosition =
                    if String.isEmpty value then
                        Nothing

                    else
                        parsePosition value
                            |> Maybe.andThen
                                (\position ->
                                    if isPositionOnSize boardSize position then
                                        Just position

                                    else
                                        Nothing
                                )

                maybeTime =
                    readValue node "DT"
                        |> Maybe.andThen String.toInt
                        |> Maybe.map Time.millisToPosix

                extraInfos =
                    List.filter
                        (\gameInfo ->
                            gameInfo.attribute
                                /= "B"
                                && gameInfo.attribute
                                /= "W"
                                && not (gameInfo.attribute == "DT" && maybeTime /= Nothing)
                        )
                        node

                withExtras move =
                    ( move, extraInfos )
            in
            case ( maybePosition, maybeTime ) of
                ( Just position, Just at ) ->
                    withExtras (Move.fromPlayerAndPositionAndTime player position at)

                ( Just position, Nothing ) ->
                    withExtras (Move.fromPlayerAndPosition player position)

                ( Nothing, Just at ) ->
                    withExtras (Move.passAt player at)

                ( Nothing, Nothing ) ->
                    withExtras (Move.pass player)
    in
    case readValue node "B" of
        Just value ->
            Just (moveFor Player.black value)

        Nothing ->
            readValue node "W"
                |> Maybe.map (moveFor Player.white)


sgfSpaces : Parser ()
sgfSpaces =
    Parser.chompWhile
        (\character ->
            character
                == ' '
                || character
                == '\n'
                || character
                == '\u{000D}'
                || character
                == '\t'
                || character
                == '\u{FEFF}'
        )


sgfSymbol : String -> Parser ()
sgfSymbol symbol =
    Parser.succeed ()
        |. Parser.symbol symbol
        |. sgfSpaces


gameTree : List SgfNode -> List SgfTree -> SgfTree
gameTree sequence variations =
    SgfTree { sequence = sequence, variations = variations }


gameTreeParser : Parser SgfTree
gameTreeParser =
    Parser.succeed gameTree
        |. sgfSymbol "("
        |= sequenceParser
        |= variationsParser
        |. sgfSymbol ")"


sequenceParser : Parser (List SgfNode)
sequenceParser =
    Parser.succeed (::)
        |= nodeParser
        |= Parser.loop [] sequenceParserHelper


sequenceParserHelper : List SgfNode -> Parser (Parser.Step (List SgfNode) (List SgfNode))
sequenceParserHelper reversedNodes =
    Parser.oneOf
        [ Parser.succeed (\node -> Parser.Loop (node :: reversedNodes))
            |= nodeParser
        , Parser.succeed (Parser.Done (List.reverse reversedNodes))
        ]


nodeParser : Parser SgfNode
nodeParser =
    Parser.succeed identity
        |. sgfSymbol ";"
        |= gameInfosParser


variationsParser : Parser (List SgfTree)
variationsParser =
    Parser.loop [] variationsParserHelper


variationsParserHelper : List SgfTree -> Parser (Parser.Step (List SgfTree) (List SgfTree))
variationsParserHelper reversedTrees =
    Parser.oneOf
        [ Parser.succeed (\tree -> Parser.Loop (tree :: reversedTrees))
            |= Parser.lazy (\_ -> gameTreeParser)
        , Parser.succeed (Parser.Done (List.reverse reversedTrees))
        ]


propertyValueParser : Parser String
propertyValueParser =
    Parser.succeed String.concat
        |. Parser.symbol "["
        |= Parser.loop [] propertyValueParserHelper


propertyValueParserHelper : List String -> Parser (Parser.Step (List String) (List String))
propertyValueParserHelper reversedChunks =
    Parser.oneOf
        [ Parser.succeed (Parser.Done (List.reverse reversedChunks))
            |. Parser.symbol "]"
        , Parser.succeed (\chunk -> Parser.Loop (chunk :: reversedChunks))
            |= escapedValueParser
        , Parser.succeed (\chunk -> Parser.Loop (chunk :: reversedChunks))
            |= rawValueChunkParser
        ]


escapedValueParser : Parser String
escapedValueParser =
    Parser.succeed
        (\escaped ->
            if escaped == "\n" || escaped == "\u{000D}" then
                ""

            else
                escaped
        )
        |. Parser.symbol "\\"
        |= (Parser.getChompedString <|
                Parser.succeed ()
                    |. Parser.chompIf (\_ -> True)
           )


rawValueChunkParser : Parser String
rawValueChunkParser =
    Parser.getChompedString <|
        Parser.succeed ()
            |. Parser.chompIf (\character -> character /= ']' && character /= '\\')
            |. Parser.chompWhile (\character -> character /= ']' && character /= '\\')


propertyValuesParser : Parser (List String)
propertyValuesParser =
    Parser.loop [] propertyValuesParserHelper


propertyValuesParserHelper : List String -> Parser (Parser.Step (List String) (List String))
propertyValuesParserHelper values =
    Parser.oneOf
        [ Parser.succeed (\value -> Parser.Loop (value :: values))
            |= propertyValueParser
        , if List.isEmpty values then
            Parser.problem "an SGF property needs at least one value"

          else
            Parser.succeed (Parser.Done (List.reverse values))
        ]


gameInfoParser : Parser GameInfo
gameInfoParser =
    Parser.succeed infoWithValues
        |= (Parser.getChompedString <|
                Parser.succeed ()
                    |. Parser.chompIf Char.isUpper
                    |. Parser.chompWhile Char.isUpper
           )
        |. sgfSpaces
        |= propertyValuesParser
        |. sgfSpaces


gameInfosParser : Parser GameInfos
gameInfosParser =
    Parser.loop [] gameInfosParserHelper


gameInfosParserHelper : GameInfos -> Parser (Parser.Step GameInfos GameInfos)
gameInfosParserHelper gameInfos =
    Parser.oneOf
        [ Parser.succeed (\gameInfo -> Parser.Loop (gameInfo :: gameInfos))
            |= gameInfoParser
        , Parser.succeed (Parser.Done (List.reverse gameInfos))
        ]


toBoard : Game -> Board
toBoard game =
    let
        boardWithSetup =
            List.foldl
                (\position board -> Board.put (Move.fromPlayerAndPosition Player.black position) board)
                (Board.square (BoardSize.toInt game.boardSize))
                game.handicap.positions
    in
    List.foldl Board.applyPlay boardWithSetup game.moves


toTurn : Game -> Player
toTurn game =
    if modBy 2 (List.length game.moves) == 0 then
        game.firstPlayer

    else
        Player.next game.firstPlayer


makeMove : Game -> Move -> Game
makeMove game move =
    { game
        | moves = game.moves ++ [ move ]
        , moveInfos = game.moveInfos ++ [ [] ]
    }


undoMove : Game -> Game
undoMove game =
    { game
        | moves = Maybe.withDefault [] (ListExtra.init game.moves)
        , moveInfos = Maybe.withDefault [] (ListExtra.init game.moveInfos)
    }


isStarted : Game -> Bool
isStarted game =
    not (List.isEmpty game.moves)


handicapPositions : Game -> List Position
handicapPositions game =
    game.handicap.positions


handicapCount : Game -> Int
handicapCount game =
    List.length game.handicap.positions


handicapStyle : Game -> HandicapStyle
handicapStyle game =
    game.handicap.style


nextHandicapCount : Game -> Int
nextHandicapCount game =
    case handicapCount game of
        0 ->
            2

        count ->
            if count >= 9 then
                0

            else
                count + 1


setHandicapCount : Int -> Game -> Game
setHandicapCount requestedCount game =
    if isStarted game then
        game

    else
        let
            count =
                if requestedCount < 2 then
                    0

                else
                    min 9 requestedCount

            positions =
                standardHandicapPositions game.boardSize count
        in
        { game
            | handicap = { positions = positions, style = Fixed }
            , firstPlayer =
                if List.isEmpty positions then
                    Player.black

                else
                    Player.white
        }


setBoardSize : BoardSize -> Game -> Game
setBoardSize boardSize game =
    if isStarted game then
        game

    else
        { game | boardSize = boardSize }
            |> setHandicapCount (handicapCount game)


startCustomHandicap : Game -> Game
startCustomHandicap game =
    if isStarted game || handicapCount game == 0 then
        game

    else
        { game | handicap = { positions = game.handicap.positions, style = Custom } }


moveHandicapStone : Position -> Position -> Game -> Game
moveHandicapStone from to game =
    if
        isStarted game
            || not (List.member from game.handicap.positions)
            || List.member to game.handicap.positions
            || not (isPositionOnSize game.boardSize to)
    then
        game

    else
        { game
            | handicap =
                { positions =
                    List.map
                        (\position ->
                            if position == from then
                                to

                            else
                                position
                        )
                        game.handicap.positions
                , style = Custom
                }
        }


standardHandicapPositions : BoardSize -> Int -> List Position
standardHandicapPositions boardSize count =
    let
        size =
            BoardSize.toInt boardSize

        low =
            if size == 9 then
                3

            else
                4

        high =
            size + 1 - low

        middle =
            (size + 1) // 2

        lowerLeft =
            ( low, high )

        upperRight =
            ( high, low )

        lowerRight =
            ( high, high )

        upperLeft =
            ( low, low )

        center =
            ( middle, middle )

        middleLeft =
            ( low, middle )

        middleRight =
            ( high, middle )

        upperMiddle =
            ( middle, low )

        lowerMiddle =
            ( middle, high )
    in
    case count of
        1 ->
            [ center ]

        2 ->
            [ upperRight, lowerLeft ]

        3 ->
            [ upperRight, lowerLeft, lowerRight ]

        4 ->
            [ upperRight, lowerLeft, lowerRight, upperLeft ]

        5 ->
            [ upperRight, lowerLeft, lowerRight, upperLeft, center ]

        6 ->
            [ upperRight, lowerLeft, lowerRight, upperLeft, middleLeft, middleRight ]

        7 ->
            [ upperRight, lowerLeft, lowerRight, upperLeft, middleLeft, middleRight, center ]

        8 ->
            [ upperRight, lowerLeft, lowerRight, upperLeft, middleLeft, middleRight, upperMiddle, lowerMiddle ]

        9 ->
            [ upperRight, lowerLeft, lowerRight, upperLeft, middleLeft, middleRight, upperMiddle, lowerMiddle, center ]

        _ ->
            []
