module MoveTests exposing (..)

import Dict exposing (Dict)
import Expect exposing (Expectation)
import Fuzz exposing (Fuzzer, constant, int, intRange, list, string)
import Move exposing (Move(..))
import Parser exposing (Parser)
import Player exposing (Player(..))
import Set exposing (Set)
import Test exposing (..)
import Time


suite : Test
suite =
    describe "Move"
        [ describe "fromSgf"
            [ test "normal black" <|
                \_ ->
                    Expect.equal (Parser.run Move.fromSgf "B[af]")
                        (Result.Ok (Move.fromPlayerAndPosition Player.Black ( 1, 6 )))
            , test "timed white" <|
                \_ ->
                    Expect.equal (Parser.run Move.fromSgf "W[fa]DT[123]")
                        (Result.Ok (Move.fromPlayerAndPositionAndTime Player.White ( 6, 1 ) (Time.millisToPosix 123)))
            , test "normal white" <|
                \_ ->
                    Expect.equal (Parser.run Move.fromSgf "W[af]")
                        (Result.Ok (Move.fromPlayerAndPosition Player.White ( 1, 6 )))
            , test "timed black" <|
                \_ ->
                    Expect.equal (Parser.run Move.fromSgf "B[fa]DT[123]")
                        (Result.Ok (Move.fromPlayerAndPositionAndTime Player.Black ( 6, 1 ) (Time.millisToPosix 123)))
            , test "pass" <|
                \_ ->
                    Expect.equal (Parser.run Move.fromSgf "B[]")
                        (Result.Ok (Move.pass Player.Black))
            , test "timed pass" <|
                \_ ->
                    Expect.equal (Parser.run Move.fromSgf "W[]DT[456]")
                        (Result.Ok (Move.passAt Player.White (Time.millisToPosix 456)))
            ]
        , describe "toSgf"
            [ test "normal" <|
                \_ ->
                    Expect.equal (Move.toSgf (Move.fromPlayerAndPosition Player.Black ( 1, 6 )))
                        "B[af]"
            , test "timed" <|
                \_ ->
                    Expect.equal (Move.toSgf (Move.fromPlayerAndPositionAndTime Player.White ( 6, 1 ) (Time.millisToPosix 123)))
                        "W[fa]DT[123]"
            , test "timed pass" <|
                \_ ->
                    Expect.equal (Move.toSgf (Move.passAt Player.Black (Time.millisToPosix 456)))
                        "B[]DT[456]"
            ]
        ]
