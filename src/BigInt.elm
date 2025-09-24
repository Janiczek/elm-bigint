module BigInt exposing
  ( BigInt
  , fromInt, fromString
  , toInt
  , compare
  )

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
toInt bi =
  if isTooLargeForInt bi then
    Nothing
  else
    Debug.todo "toInt"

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
  Nothing
