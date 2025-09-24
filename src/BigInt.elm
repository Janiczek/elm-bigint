module BigInt exposing
  ( BigInt
  , fromInt, fromString
  , toInt
  )

{-| the List Int is a list of digits, a base-10 representation of the number, with lowest exponent first (number 159 would be represented as [9,5,1])
-}
type BigInt = BigInt (List Int)

base : Int
base = 10

fromInt : Int -> BigInt
fromInt n = BigInt []

toInt : BigInt -> Maybe Int
toInt (BigInt digits) =
  Nothing

fromString : String -> Maybe BigInt
fromString str =
  Nothing
