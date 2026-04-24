{-|
Module      : RomanNumbers
Description : Convert Roman numbers to integers and the other way around.
Copyright   : Beau Pullens (2099993)
              Jingxuan Zhang (2088746)

RomanNumbers is a module to convert Roman numbers to integers and vice versa. Roman numbers are represented by the characters 'M', 'D', 'C', 'L', 'X', 'V', and 'I'

-}

module RomanNumbers
    ( -- * Convert Roman numbers to integers 
      r2i
      -- * Convert integers to Roman numbers
    , i2r
    ) where


-- Implement and document r2i
-- |r2i takes a String of Roman numerals and convert into an integer
r2i :: String -> Int
r2i rs = sum (map romanValue rs)

-- | converts one Roman numeral character to corresponding interger value, if the character is not a Roman numeral, gives error
romanValue :: Char -> Int
romanValue 'I' = 1
romanValue 'V' = 5
romanValue 'X' = 10
romanValue 'L' = 50
romanValue 'C' = 100
romanValue 'D' = 500
romanValue 'M' = 1000
romanValue c   = error ("Unexpected character; '" ++ [c] ++ "' is not a Roman numeral.")

-- Implement and document i2r
-- | converts one interger to corresponding Roman numeral characters, if the value is negative, gives error
i2r :: Int -> String
i2r n
  | n < 0     = error "There are no negative Roman numbers"
  | n == 0    = ""
  | n >= 1000 = 'M' : i2r (n - 1000)
  | n >= 500  = 'D' : i2r (n - 500)
  | n >= 100  = 'C' : i2r (n - 100)
  | n >= 50   = 'L' : i2r (n - 50)
  | n >= 10   = 'X' : i2r (n - 10)
  | n >= 5    = 'V' : i2r (n - 5)
  | otherwise = 'I' : i2r (n - 1)
