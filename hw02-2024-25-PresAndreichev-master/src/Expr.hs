{-# LANGUAGE EmptyDataDeriving #-}

module Expr where

import Prelude hiding (lookup, unlines, unwords)

data Expr
  = Var String
  | Val Integer
  | Oper OperType Expr Expr
  | If Expr Expr Expr
  | SumList [Expr]
  | Sum String Expr Expr
  deriving (Show)

data OperType = Add | Mult
  deriving (Show)


type Context = [(String, Integer)]

extend :: String -> Integer -> Context -> Context
extend x n = ((x, n) :)

lookup :: String -> Context -> Maybe Integer
lookup _ [] = Nothing
lookup k ((x, v):xs)
  | k == x = Just v
  | otherwise = lookup k xs

maybeAndThen :: Maybe a -> (a -> Maybe b) -> Maybe b
maybeAndThen Nothing _ = Nothing
maybeAndThen (Just x) f = f x

infixl 1 `maybeAndThen`

traverseListMaybe :: (a -> Maybe b) -> [a] -> Maybe [b]
traverseListMaybe _ [] = Just []
traverseListMaybe f (x:xs) = 
  f x `maybeAndThen` \y ->
  traverseListMaybe f xs `maybeAndThen` \ys ->
  Just (y:ys)

freeVars :: Expr -> [String]
freeVars (Var x) = [x]
freeVars (Val _) = []
freeVars (Oper _ e1 e2) = freeVars e1 ++ freeVars e2
freeVars (If c t e) = freeVars c ++ freeVars t ++ freeVars e
freeVars (SumList es) = concatMap freeVars es
freeVars (Sum var from to) = freeVars from ++ filter (/= var) (freeVars to)

eval :: Context -> Expr -> Maybe Integer
eval ctx (Var x) = lookup x ctx

eval _   (Val n) = Just n

eval ctx (Oper op e1 e2) =
  eval ctx e1 `maybeAndThen` \v1 ->
  eval ctx e2 `maybeAndThen` \v2 ->
    case op of
      Add -> Just (v1 + v2)
      Mult -> Just (v1 * v2)

eval ctx (If cond eThen eElse) =
  eval ctx cond `maybeAndThen` \vCond ->
    if vCond == 0 then eval ctx eThen else eval ctx eElse

eval ctx (SumList es) =
  traverseListMaybe (eval ctx) es `maybeAndThen` \vals ->
    Just (sum vals)

eval ctx (Sum var lim inside) =
  eval ctx lim `maybeAndThen` \l ->
    if l < 0
      then Just 0
      else
        let go i acc
              | i > l     = Just acc
              | otherwise =
                  eval (extend var i ctx) inside `maybeAndThen` \v ->
                    go (i + 1) (acc + v)
        in go 0 0

intersperse :: a -> [a] -> [a]
intersperse _ [] = []
intersperse _ [x] = [x]
intersperse sep (x:xs) = x : sep : intersperse sep xs

unwords :: [String] -> String
unwords = concat . intersperse " "

unlines :: [String] -> String
unlines = concat . intersperse "\n"

solvingCompiler :: Bool
solvingCompiler = False

newtype RacketProgram = MkRacketProgram [RacketExpr]

data RacketExpr
  = Name String
  | List [RacketExpr]
  deriving (Show)

printRacketExpr :: RacketExpr -> String
printRacketExpr (Name s) = s
printRacketExpr (List xs) = "(" ++ unwords (map printRacketExpr xs) ++ ")"

printRacketProgram :: Context -> RacketProgram -> String
printRacketProgram _ (MkRacketProgram exprs) = unlines (map printRacketExpr exprs)

compileToRacket :: Expr -> RacketExpr
compileToRacket (Var x) = Name x
compileToRacket (Val n) = Name (show n)
compileToRacket (Oper Add e1 e2) = List [Name "+", compileToRacket e1, compileToRacket e2]
compileToRacket (Oper Mult e1 e2) = List [Name "*", compileToRacket e1, compileToRacket e2]
compileToRacket (If c t e) =
  List
    [ Name "if"
    , List [Name "=", compileToRacket c, Name "0"]
    , compileToRacket t
    , compileToRacket e
    ]
compileToRacket (SumList es) =
  List (Name "+" : map compileToRacket es)
compileToRacket (Sum var lim body) =
  -- (apply + (map (lambda (var) <body>) (range 0 (+ lim 1))))
  List
    [ Name "apply"
    , Name "+"
    , List
        [ Name "map"
        , List [ Name "lambda", List [Name var], compileToRacket body ]
        , List [ Name "range", Name "0", List [Name "+", compileToRacket lim, Name "1"] ]
        ]
    ]


sequenceVals :: [Expr] -> Maybe [Integer]
sequenceVals []               = Just []
sequenceVals (Val n : rest)   =
  case sequenceVals rest of
    Just ns -> Just (n : ns)
    Nothing -> Nothing
sequenceVals (_ : _)          = Nothing

solvingPartialEval :: Bool
solvingPartialEval = False

partialEval :: Expr -> Expr
partialEval (Val n) = Val n
partialEval (Var x) = Var x

partialEval (Oper op e1 e2) =
  let e1' = partialEval e1
      e2' = partialEval e2
  in case (e1', e2') of
       (Val v1, Val v2) ->
         case op of
           Add  -> Val (v1 + v2)
           Mult  -> Val (v1 * v2)
       _ -> Oper op e1' e2'

partialEval (If c t e) =
  let c' = partialEval c
      t' = partialEval t
      e' = partialEval e
  in case c' of
       Val v -> if v == 0 then t' else e'
       _     -> If c' t' e'

partialEval (SumList es) =
  let es' = map partialEval es
  in case sequenceVals es' of
       Just vs -> Val (sum vs)
       Nothing -> SumList es'

partialEval (Sum var lim body) =
  Sum var (partialEval lim) (partialEval body)

solvingSum :: Bool
solvingSum = False
