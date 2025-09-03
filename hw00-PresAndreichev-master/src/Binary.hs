module Binary where

data Binary
  = End
  | Binary :. Bit
  deriving (Show)

data Bit = Zero | One
  deriving (Show)

infixl 6 :.

succBinary :: Binary -> Binary
succBinary End = End :. One
succBinary (one_bit:.Zero) = one_bit:.One
succBinary (one_bit:.One) = succBinary one_bit:.Zero

integerToBinary :: Integer -> Binary
integerToBinary 0 = End -- Here i forgot to add this case and when i try to run the funtion... the terminal went boom 
integerToBinary number = if even number
  then integerToBinary (div number 2):.Zero
  else integerToBinary (div number 2):.One


binaryToInteger :: Binary -> Integer
binaryToInteger End = 0 
binaryToInteger (one_bit:.Zero) = 2 * binaryToInteger one_bit
binaryToInteger (one_bit:.One) = 1 + 2*binaryToInteger one_bit

hasLeadingZero :: Binary -> Bool
hasLeadingZero End = False
hasLeadingZero (End:.One)=False
hasLeadingZero (End:.Zero) = True
hasLeadingZero (onebit:._)= hasLeadingZero onebit

isEnd :: Binary -> Bool
isEnd End = True
isEnd _ = False

canonicalise :: Binary -> Binary
canonicalise End = End
canonicalise (one_bits :. One) = canonicalise one_bits :. One
canonicalise (one_bits :. Zero) = 
    case canonicalise one_bits of
      End -> End
      rest -> rest :. Zero

addBinary :: Binary -> Binary -> Binary
addBinary eine End = eine
addBinary End eine = eine
addBinary (first_bit:.Zero)(second_bit:.Zero)= addBinary first_bit second_bit :. Zero
addBinary (first_bit:.One)(second_bit:.One) = succBinary(addBinary first_bit second_bit) :. Zero
addBinary (first_bit:.One)(second_bit:.Zero)= addBinary first_bit second_bit :. One
addBinary (first_bit:.Zero)(second_bit:.One)= addBinary first_bit second_bit :. One
