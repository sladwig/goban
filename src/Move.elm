module Move exposing
    ( Move(..)
    , decoder
    , encode
    , fromPlayerAndPosition
    , fromPlayerAndPositionAndTime
    , fromSgf
    , pass
    , passAt
    , playerOf
    , positionOf
    , toSgf
    , toString
    )

import Json.Decode as Decode exposing (Decoder)
import Json.Decode.Pipeline exposing (hardcoded, optional, required)
import Json.Encode as E
import Parser exposing ((|.), (|=), Parser)
import Player exposing (Player)
import Position exposing (Position)
import Time


type Move
    = Timed
        { player : Player
        , position : Position
        , at : Time.Posix
        }
    | Normal
        { player : Player
        , position : Position
        }
    | Pass
        { player : Player
        , at : Maybe Time.Posix
        }


playerOf : Move -> Player
playerOf move =
    case move of
        Timed { player } ->
            player

        Normal { player } ->
            player

        Pass { player } ->
            player


positionOf : Move -> Maybe Position
positionOf move =
    case move of
        Timed { position } ->
            Just position

        Normal { position } ->
            Just position

        Pass _ ->
            Nothing


toString : Move -> String
toString move =
    case move of
        Timed m ->
            Player.toString m.player ++ Position.toString m.position ++ "@" ++ String.fromInt (Time.posixToMillis m.at)

        Normal m ->
            Player.toString m.player ++ Position.toString m.position

        Pass m ->
            Player.toString m.player
                ++ " pass"
                ++ (case m.at of
                        Just at ->
                            "@" ++ String.fromInt (Time.posixToMillis at)

                        Nothing ->
                            ""
                   )


encode : Move -> E.Value
encode move =
    case move of
        Timed m ->
            E.object
                [ ( "player", Player.encode m.player )
                , ( "position", Position.encode m.position )
                , ( "at", E.int (Time.posixToMillis m.at) )
                ]

        Normal m ->
            E.object
                [ ( "player", Player.encode m.player )
                , ( "position", Position.encode m.position )
                ]

        Pass m ->
            E.object
                ([ ( "player", Player.encode m.player )
                 , ( "pass", E.bool True )
                 ]
                    ++ (case m.at of
                            Just at ->
                                [ ( "at", E.int (Time.posixToMillis at) ) ]

                            Nothing ->
                                []
                       )
                )


fromPlayerAndPosition : Player -> Position -> Move
fromPlayerAndPosition player position =
    Normal { player = player, position = position }


fromPlayerAndPositionAndTime : Player -> Position -> Time.Posix -> Move
fromPlayerAndPositionAndTime player position at =
    Timed { player = player, position = position, at = at }


pass : Player -> Move
pass player =
    Pass { player = player, at = Nothing }


passAt : Player -> Time.Posix -> Move
passAt player at =
    Pass { player = player, at = Just at }


decoder : Decoder Move
decoder =
    Decode.oneOf
        [ Decode.map3 fromPlayerAndPositionAndTime
            (Decode.field "player" Player.decoder)
            (Decode.field "position" Position.decoder)
            (Decode.map Time.millisToPosix (Decode.field "at" Decode.int))
        , Decode.map2 fromPlayerAndPosition
            (Decode.field "player" Player.decoder)
            (Decode.field "position" Position.decoder)
        ]


toSgf : Move -> String
toSgf move =
    case move of
        Timed m ->
            Player.toSgf (.player m) ++ "[" ++ Position.toSgf (.position m) ++ "]DT[" ++ String.fromInt (Time.posixToMillis m.at) ++ "]"

        Normal m ->
            Player.toSgf (.player m) ++ "[" ++ Position.toSgf (.position m) ++ "]"

        Pass m ->
            Player.toSgf m.player
                ++ "[]"
                ++ (case m.at of
                        Just at ->
                            "DT[" ++ String.fromInt (Time.posixToMillis at) ++ "]"

                        Nothing ->
                            ""
                   )


timefromSgf : Parser Time.Posix
timefromSgf =
    Parser.succeed Time.millisToPosix
        |= Parser.int


fromParsing : Player -> Maybe Position -> Maybe Time.Posix -> Move
fromParsing player maybePosition maybeTime =
    case ( maybePosition, maybeTime ) of
        ( Just position, Just at ) ->
            fromPlayerAndPositionAndTime player position at

        ( Just position, Nothing ) ->
            fromPlayerAndPosition player position

        ( Nothing, Just at ) ->
            passAt player at

        ( Nothing, Nothing ) ->
            pass player


fromSgf : Parser Move
fromSgf =
    Parser.succeed fromParsing
        |= Player.fromSgf
        |. Parser.symbol "["
        |= Parser.oneOf
            [ Parser.map Just Position.fromSgf
            , Parser.succeed Nothing
            ]
        |. Parser.symbol "]"
        |= Parser.oneOf
            [ Parser.succeed Just
                |. Parser.token "DT"
                |. Parser.symbol "["
                |= timefromSgf
                |. Parser.symbol "]"
            , Parser.succeed Nothing
            ]
