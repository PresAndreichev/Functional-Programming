{-# LANGUAGE LambdaCase #-}
module Lib where

import           Control.Monad
import           Control.Monad.Reader
import           Control.Monad.State.Strict
import           Control.Monad.Except
import           Data.Char (toLower, isAlpha)
import           Data.Function (on)
import           Data.List (group, sort, sortOn, foldl', intercalate)
import           Data.Map.Strict (Map)
import qualified Data.Map.Strict as M
import           Data.Set (Set)
import qualified Data.Set as S
import           Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.IO as TIO
import           System.Environment (getArgs)
import           System.Random (StdGen, newStdGen, randomR)
import           GHC.Generics (Generic)


data Mode = Play | Assistant deriving (Eq, Show)
data Difficulty = Normal | Easy | Expert deriving (Eq, Show)

data Env = Env
  { envLen   :: Int
  , envDict  :: Set Text   
  , envLevel :: Difficulty
  , envMode  :: Mode
  , envFile  :: FilePath   
  }

data GameState = GameState
  { gsSecret    :: Maybe Text      -- only in Play
  , gsCand      :: Set Text        -- current candidate set W (assistant or constraints in game)
  , gsLieLeft   :: Bool            -- only in Expert Play: one lie available
  , gsHistory   :: [([Color],Text)]-- (feedback, guess), newest first
  , gsRng       :: StdGen
  } deriving (Show)


type App = ReaderT Env (StateT GameState (ExceptT String IO))

runApp :: Env -> GameState -> App a -> IO (Either String (a, GameState))
runApp env st m = runExceptT (runStateT (runReaderT m env) st)

data Color = Gray | Yellow | Green deriving (Eq, Ord, Show, Enum, Bounded)

paint :: [Color] -> String
paint = concatMap (\case
  Gray   -> "⬛"
  Yellow -> "🟨"
  Green  -> "🟩")


feedback :: Text -> Text -> [Color]
feedback secret guess =
  let s = T.unpack secret
      g = T.unpack guess
      greens = zipWith (\sc gc -> if sc == gc then Green else Gray) s g
      -- count remaining letters from secret that weren't green
      multSecret :: Map Char Int
      multSecret =
        foldl'
          (\m (sc, gr) -> if gr == Green then m else M.insertWith (+) sc 1 m)
          M.empty
          (zip s greens)
      --assign Yellow where letter exists in leftover multiset
      (_m', res) = mapAccumLYellow multSecret (zip3 s g greens)
  in res
  where
    mapAccumLYellow :: Map Char Int -> [(Char, Char, Color)] -> (Map Char Int, [Color])
    mapAccumLYellow m [] = (m, [])
    mapAccumLYellow m ((sc, gc, col) : xs)
      | col == Green =
          let (m', rest) = mapAccumLYellow m xs
          in  (m', Green : rest)
      | otherwise =
          case M.lookup gc m of
            Just k | k > 0 ->
              let m1         = M.insert gc (k - 1) m
                  (m', rest) = mapAccumLYellow m1 xs
              in  (m', Yellow : rest)
            _ ->
              let (m', rest) = mapAccumLYellow m xs
              in  (m', Gray : rest)


consistent :: Text -> [Color] -> Text -> Bool
consistent guess fb w = feedback w guess == fb -- filter the candidates(words), if a word is ok with a move and the colors

patternKey :: [Color] -> String -- prawi duma wuv format na cvetove
patternKey = map (\c -> case c of {Gray->'0'; Yellow->'1'; Green->'2'})


loadDict :: FilePath -> Int -> IO (Set Text) -- зарежда думите, които са с дължина n от речника
loadDict file n = do
  raw <- TIO.readFile file
  let ws = S.fromList
         . filter ((==n) . T.length)
         . map (T.toLower . T.filter isAlpha)
         . T.lines
         $ raw
  pure ws


scoreGuess :: Set Text -> Text -> Int
scoreGuess w guess =
  -- оценява колко добре е дадена дума като вариант и след това изчислява колко добре разделя множеството на кандидати
  let patterns = M.fromListWith (+)
                [ (patternKey (feedback s guess), 1) | s <- S.toList w ]
      tot = S.size w
  in sum [ n * (tot - n) | n <- M.elems patterns ]

bestGuess :: Set Text -> Text -- намира думата с най-висока оценка/ и взима най-доброто предположение за Assistant
bestGuess w =
  let ws = S.toList w
  in fst . maximumBySnd $ [ (m, scoreGuess w m) | m <- ws ]
  where
    maximumBySnd :: Ord b => [(a,b)] -> (a,b)
    maximumBySnd = last . sortOn snd

-- Check user guess vs constraints derived from history (that is only for easy mode)
contradictionMsg :: Env -> Text -> [([Color],Text)] -> Maybe String
contradictionMsg env guess hist =
  let w = foldl' (\acc (fb,g) -> S.filter (\w0 -> consistent g fb w0) acc) (envDict env) hist
  in if T.length guess /= envLen env then Just "Грешна дължина."
     else if not (guess `S.member` envDict env) then Just "Думата не е в речника."
     else if not (guess `S.member` w) then Just "Думата противоречи на досегашните цветове."
     else Nothing


-- Random helpers
uniformPick :: [a] -> App a
uniformPick [] = throwError "Празен избор."
uniformPick xs = do
  st <- get
  let (i, g') = randomR (0, length xs - 1) (gsRng st)
  put st{ gsRng = g' }
  pure (xs !! i)


chooseSecret :: App Text -- choose random element from the dict for a secret word(play mode)
chooseSecret = do
  env <- ask
  if S.null (envDict env)
    then throwError "Речникът е празен!"
    else uniformPick (S.toList (envDict env))

-- possibly lie once in Expert: pick an alternative feedback that is self-consistent
maybeLie :: Text -> Text -> [([Color],Text)] -> App ([Color], Bool)
maybeLie secret guess hist = do
  env <- ask
  st  <- get
  let trueFb = feedback secret guess
  if envLevel env /= Expert || not (gsLieLeft st)
    then pure (trueFb, False)
    else do
      -- Build candidate consistent set W (including previous history)
      let w0 = foldl' (\acc (fb,g) -> S.filter (\w -> consistent g fb w) acc) (envDict env) hist
      -- Consider all alternative patterns for this guess that keep W' non-empty
      let pats = S.fromList [ feedback w guess | w <- S.toList w0 ]
          alts = S.toList (S.delete trueFb pats)
      case alts of
        [] -> pure (trueFb, False)
        _  -> do
          -- choose a pattern that leaves the largest W' (to confuse)
          let scored = [ let w' = S.filter (consistent guess p) w0
                         in (p, S.size w')
                       | p <- alts ]
              (pBest,_) = last (sortOn snd scored)
          pure (pBest, True)

playLoop :: App ()
playLoop = do
  env <- ask
  st  <- get
  sec <- case gsSecret st of
           Just s  -> pure s
           Nothing -> chooseSecret
  modify' (\s -> s{ gsSecret = Just sec })
  
  let go = do
        liftIO $ putStr $ "Въведи дума (" ++ show (envLen env) ++ "): "
        g <- T.strip . T.toLower <$> liftIO TIO.getLine
        
        -- Проверка дали думата е вече въведена в историята
        st1 <- get
        if any (\(_, prevGuess) -> prevGuess == g) (gsHistory st1)
          then do
            liftIO $ putStrLn "Грешка: Тази дума вече е била въведена!"
            go
          else do
            -- Проверка за дължина на думата
            if T.length g /= envLen env then 
              liftIO (putStrLn "Грешна дължина.") >> go
            else do
              -- Проверка дали думата е в речника
              if not (g `S.member` envDict env) then 
                liftIO (putStrLn "Грешка: такава дума няма в речника.") >> go
              else do
                case envLevel env of
                  Easy ->
                    case contradictionMsg env g (gsHistory st1) of
                      Just msg -> liftIO (putStrLn ("[помощ] " ++ msg)) >> pure ()
                      Nothing  -> pure ()
                  _    -> pure ()
                let trueFb = feedback sec g
                (fb, lied) <- maybeLie sec g (gsHistory st1)
                when lied $ modify' (\s -> s{ gsLieLeft = False })
                modify' (\s -> s{ gsHistory = (fb, g):gsHistory s })
                liftIO $ putStrLn (paint fb ++ "  (" ++ T.unpack g ++ ")")
                if fb == replicate (envLen env) Green
                  then liftIO (putStrLn "Поздравления! Позна!") >> pure ()
                  else go
  go


assistantLoop :: App ()
assistantLoop = do
  env <- ask -- чете от текущата среда
  st  <- get -- текущо състояние
  let w = gsCand st -- всичките кандидати, които са възможни
  when (S.null w) $
    throwError "Невъзможен вариант: няма нито една такава дума от речника, която да знам."
  let g = bestGuess w -- избира най-добрата дума от множеството кандидати
  liftIO $ putStrLn $ "Моят ход: " ++ T.unpack g
  liftIO $ putStrLn $ "Въведи цветовете (0=сиво,1=жълто,2=зелено), общо " ++ show (envLen env) ++ ":"
  patStr <- getPattern (envLen env)   -- вече е App String, викаме  помощна функция getPattern, която чете низ от конзолата и гледеа дали е n символа и е 0 или 1 или 2
  let fb = map (\c -> case c of
                        '0' -> Gray; '1' -> Yellow; '2' -> Green
                        _   -> Gray) patStr
  -- обнови и филтрирай кандидатите
  let w' = S.filter (consistent g fb) w
  when (S.null w') $ do
    liftIO $ putStrLn "Внимание: тези цветове си противоречат (няма дума, която да ги спазва)!"
  modify' (\s -> s{ gsCand = w', gsHistory = (fb,g):gsHistory s }) --обновяваме множесвтото от състояния
  if fb == replicate (envLen env) Green
     then liftIO $ putStrLn "Готово: това беше думата!"
     else assistantLoop
  where
    getPattern n = do
      s <- T.unpack . T.strip <$> liftIO TIO.getLine
      if length s == n && all (`elem` "012") s then pure s
      else do
        liftIO $ putStrLn "Невалиден вход. Пример:02011"
        getPattern n

-- set up 

data Options = Options
  { optMode   :: Mode
  , optLen    :: Int
  , optFile   :: FilePath
  , optLevel  :: Difficulty
  } deriving (Show)

parseArgs :: IO Options
parseArgs = do
  as <- getArgs
  let help = unlines
        [ "Usage:"
        , "  wordle game [--len N] [--dict oxford3000.txt] [--easy|--expert]"
        , "  wordle assistant [--len N] [--dict oxford3000.txt]"
        ]
      go xs =
        case xs of
          ("game":rest)      -> parse rest (Options Play 5 "oxford3000.txt" Normal)
          ("assistant":rest) -> parse rest (Options Assistant 5 "oxford3000.txt" Normal)
          _                  -> Left help
      parse [] o = Right o
      parse ("--len":n:xs) o
        | all (`elem` ("0123456789"::String)) n
        = parse xs o{ optLen = read n }
      parse ("--dict":f:xs) o = parse xs o{ optFile = f }
      parse ("--easy":xs)    o = parse xs o{ optLevel = Easy }
      parse ("--expert":xs)  o = parse xs o{ optLevel = Expert }
      parse (_:_) _ = Left help
  case go as of
    Left msg -> putStrLn msg >> fail "bad args"
    Right o  -> pure o

-- That function will be used for running the program. It will be used in the Main.hs

runWordle :: Mode -> [String] -> IO ()
runWordle mode args = do  -- mode = game/assistant, докато args - аргументите след това
  dict <- loadDict (args !! 1) (read (args !! 0)) -- приема дължината на думата и файла за речника
  let env = Env -- създава начална среда
        { envLen   = read (args !! 0)
        , envDict  = dict
        , envLevel = parseDifficulty (args !! 2)
        , envMode  = mode
        , envFile  = args !! 1
        }
  rng  <- newStdGen -- генератора за рандом
  let st0 = GameState
        { gsSecret  = Nothing
        , gsCand    = dict
        , gsLieLeft = True
        , gsHistory = []
        , gsRng     = rng
        }
  res <- runApp env st0 $ case mode of -- стартираме приложението с начална среда и състояние 
    Play      -> playLoop
    Assistant -> assistantLoop
  case res of
    Left err -> putStrLn ("Грешка: " ++ err)
    Right _  -> pure ()

parseDifficulty :: String -> Difficulty
parseDifficulty "easy"    = Easy
parseDifficulty "expert"  = Expert
parseDifficulty _         = Normal