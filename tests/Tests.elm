module Tests exposing (suite)

import Expect exposing (Expectation)
import Fuzz exposing (Fuzzer)
import Test exposing (Test)
import BigInt


suite : Test
suite =
    Test.describe "BigInt"
      [ Test.fuzz
          Fuzz.int
          "fromInt / toInt" <| \int ->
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
      , Test.describe "fromString"
          [ Test.test "letters don't work" <|
              \() ->
                BigInt.fromString "abc"
                |> Expect.equal Nothing
          , Test.test "digits work" <|
              \() ->
                BigInt.fromString "123"
                |> Expect.equal Nothing
          , Test.test "huge numbers work" <|
              \() ->
                BigInt.fromString
                  "90071992547409910"
                |> Expect.notEqual Nothing
          , Test.fuzz
              Fuzz.int
              "fromInt / toInt" <| \int ->
              int
              |> String.fromInt
              |> BigInt.fromString
              |> Maybe.andThen BigInt.toInt
              |> Expect.equal (Just int)
          ]
      ]
