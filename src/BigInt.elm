module BigInt exposing
  ( BigInt
  , fromInt, fromString
  , toInt
  , compare
  )

import Maybe.Extra

type BigInt = BigInt
  { isNegative : Bool
  , digits : List Int
      -- lowest first (159 = [9,5,1])
  }

base : Int
base = 10

fromInt : Int -> BigInt
fromInt n =
  let
      isNegative = n < 0
      go : List Int -> Int -> List Int
      go acc rest =
        if rest == 0 then
          if n == 0 then
            (0 :: acc)
          else
            acc
        else
          let
              last = remainderBy base rest 
              newRest = rest // base
          in
          go (last :: acc) newRest
  in
  BigInt 
    { isNegative = isNegative
    , digits = List.reverse (go [] (abs n))
    }

toInt : BigInt -> Maybe Int
toInt ((BigInt a) as bi) =
  if isTooLargeForInt bi then
    Nothing
  else
    let
        sign = if a.isNegative then -1 else 1
        absNum = 
          List.foldr
            (\d acc -> acc * 10 + d)
            0
            a.digits
    in
    Just (sign * absNum)

maxInt : BigInt
maxInt =
  --fromInt 9007199254740991
  BigInt
  { isNegative = False
  , digits = [1,9,9,0,4,7,4,5,2,9,9,1,7,0,0,9]
  }

isTooLargeForInt : BigInt -> Bool
isTooLargeForInt bi =
  compare bi maxInt == GT

compare : BigInt -> BigInt -> Order
compare (BigInt a) (BigInt b) =
  let
      fallthrough () =
        case Basics.compare
                (List.length a.digits)
                (List.length b.digits) of
          LT -> LT
          GT -> GT
          EQ ->
            Basics.compare
                 (List.reverse a.digits)
                 (List.reverse b.digits)
  in
  case (a.isNegative, b.isNegative) of
    (False, False) -> fallthrough ()
    (False, True) -> GT
    (True, False) -> LT
    (True, True) -> flipOrder <| fallthrough ()

flipOrder : Order -> Order
flipOrder order =
  case order of
    LT -> GT
    EQ -> EQ
    GT -> LT



fromString : String -> Maybe BigInt
fromString str =
  let
      isNegative = String.startsWith "-" str

      strWithoutMinus =
        if isNegative then 
          String.dropLeft 1 str
        else
          str
      maybeDigits =
        strWithoutMinus
        |> String.reverse
        |> String.toList
        |> Maybe.Extra.combineMap charToDigit
  in
  case maybeDigits of
    Nothing -> Nothing
    Just digits ->
        Just (BigInt 
          { isNegative = isNegative
          , digits = digits
          }
          )

charToDigit : Char -> Maybe Int
charToDigit c =
  case c of
    '0' -> Just 0
    '1' -> Just 1
    '2' -> Just 2
    '3' -> Just 3
    '4' -> Just 4
    '5' -> Just 5
    '6' -> Just 6
    '7' -> Just 7
    '8' -> Just 8
    '9' -> Just 9
    _ -> Nothing
