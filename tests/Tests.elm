module Tests exposing (suite)

import Expect exposing (Expectation)
import Fuzz exposing (Fuzzer)
import Test exposing (Test)
import BigInt


suite : Test
suite =
    Test.describe "BigInt"
      [ Test.describe "fromInt / toInt"
        [ Test.fuzz
            Fuzz.int
            "roundabout" <| \int ->
        int
        |> BigInt.fromInt
        |> BigInt.toInt
        |> Expect.equal (Just int)
      , Test.test "toInt fails on big numbers"
        <| \() ->
          -- max safe integer: 9007199254740991
          BigInt.fromString "90071992547409910"
          |> Maybe.andThen BigInt.toInt
          |> Expect.equal Nothing
        , Test.test "0" <| \() -> 
            0
            |> BigInt.fromInt
            |> BigInt.toInt
            |> Expect.equal (Just 0)
        , Test.test "-0" <| \() -> 
            -0
            |> BigInt.fromInt
            |> BigInt.toInt
            |> Expect.equal (Just 0)
        ]
      , Test.describe "fromString"
          [ Test.test "letters don't work" <|
              \() ->
                BigInt.fromString "abc"
                |> Expect.equal Nothing
          , Test.test "digits work" <|
              \() ->
                BigInt.fromString "123"
                |> Expect.equal (Just (BigInt.fromInt 123))
          , Test.test "huge numbers work" <|
              \() ->
                BigInt.fromString
                  "90071992547409910"
                |> Expect.notEqual Nothing
          , Test.fuzz
              Fuzz.int
              "roundbout" <| \int ->
              int
              |> String.fromInt
              |> BigInt.fromString
              |> Maybe.andThen BigInt.toInt
              |> Expect.equal (Just int)
          , Test.test
              "roundbout: 0" <| \() ->
              0
              |> String.fromInt
              |> BigInt.fromString
              |> Maybe.andThen BigInt.toInt
              |> Expect.equal (Just 0)
          ]
      , Test.describe "compare"
        [ Test.fuzz2 Fuzz.int Fuzz.int
            "ints behave like ints" <|
            \a b ->
              BigInt.compare
                (BigInt.fromInt a)
                (BigInt.fromInt b)
                |> Expect.equal 
                     (compare a b)
       , Test.test "pos,pos,GT,longer"
            <| \() ->
            BigInt.compare
                (BigInt.fromInt 20)
                (BigInt.fromInt 1)
                |> Expect.equal GT
        , Test.test "pos,pos,GT" <| \() ->
            BigInt.compare
                (BigInt.fromInt 2)
                (BigInt.fromInt 1)
                |> Expect.equal GT
        , Test.test "pos,pos,EQ" <| \() ->
            BigInt.compare
                (BigInt.fromInt 1)
                (BigInt.fromInt 1)
                |> Expect.equal EQ
        , Test.test "pos,pos,EQ,long" <| \() ->
            BigInt.compare
                (BigInt.fromInt 10)
                (BigInt.fromInt 10)
                |> Expect.equal EQ
        , Test.test "pos,pos,LT,longer"
            <| \() ->
            BigInt.compare
                (BigInt.fromInt 1)
                (BigInt.fromInt 20)
                |> Expect.equal LT
        , Test.test "pos,pos,LT,long"
            <| \() ->
            BigInt.compare
                (BigInt.fromInt 11)
                (BigInt.fromInt 20)
                |> Expect.equal LT
        , Test.test "pos,pos,LT" <| \() ->
            BigInt.compare
                (BigInt.fromInt 1)
                (BigInt.fromInt 2)
                |> Expect.equal LT
        , Test.test "zero,zero" <| \() ->
            BigInt.compare
                (BigInt.fromInt 0)
                (BigInt.fromInt 0)
                |> Expect.equal EQ
        , Test.test "pos,neg" <| \() ->
            BigInt.compare
                (BigInt.fromInt 1)
                (BigInt.fromInt -1)
                |> Expect.equal GT
        , Test.test "neg,pos" <| \() ->
            BigInt.compare
                (BigInt.fromInt -1)
                (BigInt.fromInt 1)
                |> Expect.equal LT
        , Test.test "neg,neg,GT" <| \() ->
            BigInt.compare
                (BigInt.fromInt -1)
                (BigInt.fromInt -2)
                |> Expect.equal GT
        , Test.test "neg,neg,GT,long" <| \() ->
            BigInt.compare
                (BigInt.fromInt -10)
                (BigInt.fromInt -20)
                |> Expect.equal GT
        , Test.test "neg,neg,LT" <| \() ->
            BigInt.compare
                (BigInt.fromInt -2)
                (BigInt.fromInt -1)
                |> Expect.equal LT
        , Test.test "neg,neg,LT,long" <| \() ->
            BigInt.compare
                (BigInt.fromInt -20)
                (BigInt.fromInt -10)
                |> Expect.equal LT
        , Test.test "neg,neg,EQ" <| \() ->
            BigInt.compare
                (BigInt.fromInt -1)
                (BigInt.fromInt -1)
                |> Expect.equal EQ
        , Test.test "x-large,LT" <| \() ->
            Maybe.map2 BigInt.compare
        (BigInt.fromString "90071992547409910")
        (BigInt.fromString "90071992547409920")
                |> Expect.equal (Just LT)
        , Test.test "x-large,EQ" <| \() ->
            Maybe.map2 BigInt.compare
        (BigInt.fromString "90071992547409920")
        (BigInt.fromString "90071992547409920")
                |> Expect.equal (Just EQ)
        , Test.test "x-large,GT" <| \() ->
            Maybe.map2 BigInt.compare
        (BigInt.fromString "90071992547409920")
        (BigInt.fromString "90071992547409910")
                |> Expect.equal (Just GT)

        ]
      ]
