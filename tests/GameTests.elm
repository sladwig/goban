module GameTests exposing (suite)

import Board
import BoardSize exposing (BoardSize(..))
import Expect
import Game exposing (Game, HandicapStyle(..))
import Move
import Parser
import Player exposing (Player(..))
import Position
import Set
import Test exposing (Test, describe, test)
import Time


parseGame : String -> Result (List Parser.DeadEnd) Game
parseGame =
    Parser.run Game.fromSgf


freshGame : Game
freshGame =
    Game.fresh Nineteen


suite : Test
suite =
    describe "Game"
        [ describe "SGF"
            [ test "fresh game writes its board size" <|
                \_ ->
                    Game.toSgf freshGame
                        |> Game.toString
                        |> String.contains "SZ[19]"
                        |> Expect.equal True
            , test "game round-trips" <|
                \_ ->
                    let
                        game =
                            Game.makeMove freshGame (Move.fromPlayerAndPosition Black ( 1, 8 ))
                    in
                    Expect.equal
                        (Ok game)
                        (parseGame (Game.toString (Game.toSgf game)))
            , test "parses a normal external game" <|
                \_ ->
                    Expect.ok (parseGame "(;GM[1]FF[4]SZ[19]KM[6.5];B[pd];W[dd])")
            , test "accepts a UTF-8 byte-order mark" <|
                \_ ->
                    parseGame "\u{FEFF}(;GM[1]FF[4]SZ[9];B[cc])"
                        |> Result.map .boardSize
                        |> Expect.equal (Ok Nine)
            , test "preserves game and move timestamps when round-tripping" <|
                \_ ->
                    let
                        imported =
                            parseGame "(;GM[1]FF[4]SZ[13]DT[2026-08-15];B[dd]DT[123];W[]DT[456])"

                        exported =
                            imported
                                |> Result.map (Game.toSgf >> Game.toString)
                    in
                    Expect.all
                        [ \_ -> Expect.equal (Ok True) (Result.map (String.contains "DT[2026-08-15]") exported)
                        , \_ -> Expect.equal (Ok True) (Result.map (String.contains "B[dd]DT[123]") exported)
                        , \_ -> Expect.equal (Ok True) (Result.map (String.contains "W[]DT[456]") exported)
                        , \_ -> Expect.equal imported (exported |> Result.andThen parseGame)
                        ]
                        ()
            , test "preserves standard SGF clock properties" <|
                \_ ->
                    parseGame "(;GM[1]FF[4]SZ[19]TM[1800]OT[5x30 byo-yomi];B[pd]BL[1792.5]OB[5];W[dd]WL[1786]OW[5])"
                        |> Result.map (Game.toSgf >> Game.toString)
                        |> Result.map
                            (\sgf ->
                                List.all
                                    (\property -> String.contains property sgf)
                                    [ "TM[1800]"
                                    , "OT[5x30 byo-yomi]"
                                    , "BL[1792.5]"
                                    , "OB[5]"
                                    , "WL[1786]"
                                    , "OW[5]"
                                    ]
                            )
                        |> Expect.equal (Ok True)
            , test "parses whitespace, annotations, passes, and the first variation" <|
                \_ ->
                    let
                        sgf =
                            """(
                              ;GM[1] FF[4] SZ[13] DT[2026-08-15]
                              ;B[dd] C[first move]
                              ;W[] DT[456]
                              (;B[jj] C[main line])
                              (;B[aa] C[other variation])
                            )"""
                    in
                    case parseGame sgf of
                        Ok game ->
                            Expect.all
                                [ \_ -> Expect.equal Thirteen game.boardSize
                                , \_ -> Expect.equal 3 (List.length game.moves)
                                , \_ -> Expect.equal (Just Black) (Board.get ( 10, 10 ) (Game.toBoard game))
                                , \_ -> Expect.equal Nothing (Board.get ( 1, 1 ) (Game.toBoard game))
                                , \_ -> Expect.equal (Move.passAt White (Time.millisToPosix 456)) (Maybe.withDefault (Move.pass Black) (List.head (List.drop 1 game.moves)))
                                ]
                                ()

                        Err errors ->
                            Expect.fail (Debug.toString errors)
            , test "keeps a 13x13 board size through an import-cache-reload round-trip" <|
                \_ ->
                    parseGame "(\n;GM[1] FF[4] SZ[13]\n;B[dd]C[uploaded]\n)"
                        |> Result.map (Game.toSgf >> Game.toString)
                        |> Result.andThen parseGame
                        |> Result.map .boardSize
                        |> Expect.equal (Ok Thirteen)
            , test "parses escaped closing brackets in property values" <|
                \_ ->
                    parseGame "(;GM[1]SZ[9]GC[a\\]b];B[cc])"
                        |> Result.map (Game.toSgf >> Game.toString)
                        |> Result.map (String.contains "GC[a\\]b]")
                        |> Expect.equal (Ok True)
            , test "parses a property with multiple values" <|
                \_ ->
                    case parseGame "(;GM[1]FF[4]SZ[19]HA[3]AB[pd][dp][pp]PL[W])" of
                        Ok game ->
                            Expect.all
                                [ \_ -> Expect.equal 3 (Game.handicapCount game)
                                , \_ -> Expect.equal White (Game.toTurn game)
                                , \_ -> Expect.equal (Just Black) (Board.get ( 16, 4 ) (Game.toBoard game))
                                ]
                                ()

                        Err errors ->
                            Expect.fail (Debug.toString errors)
            , test "handicap round-trips with standard SGF properties" <|
                \_ ->
                    let
                        game =
                            Game.fresh Thirteen
                                |> Game.setHandicapCount 5

                        sgf =
                            Game.toString (Game.toSgf game)
                    in
                    Expect.all
                        [ \_ -> Expect.equal True (String.contains "SZ[13]" sgf)
                        , \_ -> Expect.equal True (String.contains "HA[5]" sgf)
                        , \_ -> Expect.equal True (String.contains "AB[" sgf)
                        , \_ -> Expect.equal True (String.contains "PL[W]" sgf)
                        , \_ -> Expect.equal (Ok game) (parseGame sgf)
                        ]
                        ()
            , test "unsupported or missing board sizes safely default to 19" <|
                \_ ->
                    Expect.all
                        [ \_ ->
                            parseGame "(;GM[1]SZ[12])"
                                |> Result.map .boardSize
                                |> Expect.equal (Ok Nineteen)
                        , \_ ->
                            parseGame "(;GM[1])"
                                |> Result.map .boardSize
                                |> Expect.equal (Ok Nineteen)
                        ]
                        ()
            , test "single and two-letter properties can be parsed" <|
                \_ ->
                    Expect.all
                        [ \_ -> Expect.equal (Parser.run Game.gameInfoParser "G[jo]") (Ok (Game.info "G" "jo"))
                        , \_ -> Expect.equal (Parser.run Game.gameInfoParser "GO[jo na]") (Ok (Game.info "GO" "jo na"))
                        ]
                        ()
            ]
        , describe "board size"
            [ test "each supported size builds the matching board" <|
                \_ ->
                    Expect.all
                        [ \_ -> Expect.equal 9 (Board.sizeOf (Game.toBoard (Game.fresh Nine)))
                        , \_ -> Expect.equal 13 (Board.sizeOf (Game.toBoard (Game.fresh Thirteen)))
                        , \_ -> Expect.equal 19 (Board.sizeOf (Game.toBoard (Game.fresh Nineteen)))
                        ]
                        ()
            , test "changing size resets a custom placement to standard positions" <|
                \_ ->
                    let
                        game =
                            Game.fresh Nineteen
                                |> Game.setHandicapCount 2
                                |> Game.startCustomHandicap
                                |> Game.moveHandicapStone ( 16, 4 ) ( 10, 10 )
                                |> Game.setBoardSize Nine
                    in
                    Expect.all
                        [ \_ -> Expect.equal Nine game.boardSize
                        , \_ -> Expect.equal Fixed (Game.handicapStyle game)
                        , \_ -> Expect.equal (Game.standardHandicapPositions Nine 2) (Game.handicapPositions game)
                        ]
                        ()
            ]
        , describe "handicap"
            [ test "fixed handicap uses standard positions and White plays first" <|
                \_ ->
                    let
                        game =
                            Game.fresh Nineteen
                                |> Game.setHandicapCount 4
                    in
                    Expect.all
                        [ \_ -> Expect.equal 4 (Game.handicapCount game)
                        , \_ -> Expect.equal (Game.standardHandicapPositions Nineteen 4) (Game.handicapPositions game)
                        , \_ -> Expect.equal White (Game.toTurn game)
                        , \_ ->
                            Game.handicapPositions game
                                |> List.all (\position -> Board.get position (Game.toBoard game) == Just Black)
                                |> Expect.equal True
                        ]
                        ()
            , test "custom placement relocates rather than adding a move" <|
                \_ ->
                    let
                        game =
                            Game.fresh Nine
                                |> Game.setHandicapCount 2
                                |> Game.startCustomHandicap
                                |> Game.moveHandicapStone ( 7, 3 ) ( 5, 5 )
                    in
                    Expect.all
                        [ \_ -> Expect.equal Custom (Game.handicapStyle game)
                        , \_ -> Expect.equal 2 (Game.handicapCount game)
                        , \_ -> Expect.equal [] game.moves
                        , \_ -> Expect.equal (Just Black) (Board.get ( 5, 5 ) (Game.toBoard game))
                        ]
                        ()
            , test "custom placement round-trips through SGF" <|
                \_ ->
                    let
                        game =
                            Game.fresh Nine
                                |> Game.setHandicapCount 2
                                |> Game.startCustomHandicap
                                |> Game.moveHandicapStone ( 7, 3 ) ( 5, 5 )
                    in
                    Expect.equal
                        (Ok game)
                        (parseGame (Game.toString (Game.toSgf game)))
            , test "undo never removes handicap setup stones" <|
                \_ ->
                    let
                        game =
                            Game.fresh Nine
                                |> Game.setHandicapCount 3
                                |> (\prepared -> Game.makeMove prepared (Move.fromPlayerAndPosition White ( 5, 5 )))
                                |> Game.undoMove
                    in
                    Expect.all
                        [ \_ -> Expect.equal [] game.moves
                        , \_ -> Expect.equal 3 (Game.handicapCount game)
                        , \_ -> Expect.equal White (Game.toTurn game)
                        ]
                        ()
            , test "settings are locked after the first move" <|
                \_ ->
                    let
                        started =
                            Game.fresh Nineteen
                                |> (\game -> Game.makeMove game (Move.fromPlayerAndPosition Black ( 4, 4 )))
                    in
                    Expect.all
                        [ \_ -> Expect.equal started (Game.setBoardSize Nine started)
                        , \_ -> Expect.equal started (Game.setHandicapCount 4 started)
                        ]
                        ()
            ]
        , describe "standard handicap layouts" standardHandicapTests
        ]


standardHandicapTests : List Test
standardHandicapTests =
    [ Nine, Thirteen, Nineteen ]
        |> List.concatMap
            (\boardSize ->
                List.range 2 9
                    |> List.map
                        (\count ->
                            test (String.fromInt (BoardSize.toInt boardSize) ++ "x" ++ String.fromInt (BoardSize.toInt boardSize) ++ " with " ++ String.fromInt count ++ " stones") <|
                                \_ ->
                                    let
                                        positions =
                                            Game.standardHandicapPositions boardSize count
                                    in
                                    Expect.all
                                        [ \_ -> Expect.equal count (List.length positions)
                                        , \_ ->
                                            positions
                                                |> List.all (Position.isWithinSquare (BoardSize.toInt boardSize))
                                                |> Expect.equal True
                                        , \_ ->
                                            positions
                                                |> Set.fromList
                                                |> Set.size
                                                |> Expect.equal count
                                        ]
                                        ()
                        )
            )
