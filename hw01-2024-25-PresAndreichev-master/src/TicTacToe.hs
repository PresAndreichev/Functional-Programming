module TicTacToe where

import Matrix

data Marker = X | O
  deriving (Eq, Show)

type Spot = Maybe Marker

type Board = Matrix Spot

data Result = Full | HasEmpty | Wins Marker
  deriving (Show)

infixr 2 `join`

join :: Result -> Result -> Result
join (Wins m) _ = Wins m
join _ (Wins m) = Wins m
join HasEmpty _ = HasEmpty
join _ HasEmpty = HasEmpty
join Full Full = Full

checkThreeSpots :: Thrice Spot -> Result
checkThreeSpots t =
    case thriceToTriple t of
  (Just X, Just X, Just X) -> Wins X
  (Just O, Just O, Just O) -> Wins O
  (Nothing, _, _) -> HasEmpty
  (_, Nothing, _) -> HasEmpty
  (_, _, Nothing) -> HasEmpty
  _ -> Full


winnerRows :: Board -> Result
winnerRows board = foldl1 join [checkThreeSpots (getRow i board) | i <- [Zero, One, Two]]
    
winnerCols :: Board -> Result
winnerCols board = foldl1 join [checkThreeSpots (getCol j board) | j <- [Zero, One, Two]]

winnerDiags :: Board -> Result
winnerDiags board = foldl1 join [checkThreeSpots (getDiag board), checkThreeSpots (getOtherDiag board)]

winner :: Board -> Result
winner board =
    winnerRows board `join`
    winnerCols board `join`
    winnerDiags board

emptySpots :: Board -> [(Three, Three)]
emptySpots board = [ (i, j) | i <- [Zero, One, Two], j <- [Zero, One, Two], ix i j board == Nothing ]
